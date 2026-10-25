"""Рівень 3 — Transformer: fine-tuning DistilBERT (або іншої моделі з HF Hub

Запуск:  python -m src.train_transformer --variant clean
         python -m src.train_transformer --variant clean --seeds 42 --n-train 5000   # швидкий тест
         python -m src.train_transformer --model roberta-base --batch-size 8          # інша модель

Протокол:
  * Токенізатор попередньо навчений (не fit на наших даних) -> leakage немає
  * Найкраща епоха — за val F1; test оцінюється один раз
  * Спрощення CV: замість k-fold — кілька seeds на фіксованому спліті
    (повний 5-fold для transformer у 5 разів дорожчий)
"""
import argparse
import time

import numpy as np
import torch
from sklearn.metrics import f1_score
from torch.utils.data import DataLoader
from transformers import (AutoModelForSequenceClassification, AutoTokenizer,
                          DataCollatorWithPadding, get_linear_schedule_with_warmup)

from . import config as C
from .common import (ResourceTracker, classification_metrics, device_info, load_split,
                     path_size_mb, save_predictions, save_run, set_seed, subsample)


class Enc(torch.utils.data.Dataset):
    def __init__(self, enc, y=None):
        self.enc, self.y = enc, y

    def __len__(self):
        return len(self.enc["input_ids"])

    def __getitem__(self, i):
        item = {k: v[i] for k, v in self.enc.items()}
        if self.y is not None:
            item["labels"] = int(self.y[i])
        return item


@torch.no_grad()
def predict(model, loader, device, fp16):
    model.eval()
    probs = []
    for b in loader:
        b = {k: v.to(device) for k, v in b.items() if k != "labels"}
        with torch.autocast(device_type=device.type, enabled=fp16):
            logits = model(**b).logits
        probs.append(torch.softmax(logits.float(), -1)[:, 1].cpu())
    return torch.cat(probs).numpy()


def short_name(model_name: str) -> str:
    return model_name.rstrip("/").split("/")[-1].replace("-base", "").replace("-uncased", "")


def run(variant, seed, n_train, P):
    set_seed(seed)
    device = torch.device("cuda" if torch.cuda.is_available() else "cpu")
    fp16 = P["fp16"] and device.type == "cuda"
    name = short_name(P["model_name"])

    data = load_split(variant)
    Xtr, ytr, _ = subsample(*data["train"], n_train, C.SEED)
    Xva, yva, _ = data["val"]
    Xte, yte, ids_te = data["test"]

    t0 = time.perf_counter()
    tok = AutoTokenizer.from_pretrained(P["model_name"])
    kw = dict(truncation=True, max_length=P["max_len"])
    tr, va, te = Enc(tok(Xtr, **kw), ytr), Enc(tok(Xva, **kw)), Enc(tok(Xte, **kw))
    prep_s = round(time.perf_counter() - t0, 2)
    trunc_share = float(np.mean([len(x) >= P["max_len"] for x in tr.enc["input_ids"]]))

    coll = DataCollatorWithPadding(tok)
    g = torch.Generator().manual_seed(seed)
    tr_dl = DataLoader(tr, batch_size=P["batch_size"], shuffle=True, collate_fn=coll, generator=g)
    va_dl = DataLoader(va, batch_size=P["batch_size"] * 2, collate_fn=coll)
    te_dl = DataLoader(te, batch_size=P["batch_size"] * 2, collate_fn=coll)

    model = AutoModelForSequenceClassification.from_pretrained(
        P["model_name"], num_labels=2).to(device)
    no_decay = ["bias", "LayerNorm.weight", "layer_norm.weight"]
    groups = [
        {"params": [p for n, p in model.named_parameters() if not any(x in n for x in no_decay)],
         "weight_decay": P["weight_decay"]},
        {"params": [p for n, p in model.named_parameters() if any(x in n for x in no_decay)],
         "weight_decay": 0.0},
    ]
    opt = torch.optim.AdamW(groups, lr=P["lr"])
    steps = (len(tr_dl) // P["grad_accum"]) * P["epochs"]
    sched = get_linear_schedule_with_warmup(opt, int(P["warmup_ratio"] * steps), steps)
    scaler = torch.amp.GradScaler(enabled=fp16)

    history, best_f1, best_state = [], -1.0, None
    with ResourceTracker() as rt_train:
        for ep in range(1, P["epochs"] + 1):
            model.train()
            t_ep, tot = time.perf_counter(), 0.0
            opt.zero_grad(set_to_none=True)
            for step, b in enumerate(tr_dl, 1):
                b = {k: v.to(device) for k, v in b.items()}
                with torch.autocast(device_type=device.type, enabled=fp16):
                    loss = model(**b).loss / P["grad_accum"]
                scaler.scale(loss).backward()
                tot += loss.item() * P["grad_accum"]
                if step % P["grad_accum"] == 0 or step == len(tr_dl):
                    scaler.unscale_(opt)
                    torch.nn.utils.clip_grad_norm_(model.parameters(), 1.0)
                    scaler.step(opt)
                    scaler.update()
                    sched.step()
                    opt.zero_grad(set_to_none=True)
                if step % 200 == 0:
                    print(f"    step {step}/{len(tr_dl)} loss={tot / step:.4f}")
            vf1 = float(f1_score(yva, predict(model, va_dl, device, fp16) >= 0.5))
            history.append({"epoch": ep, "train_loss": round(tot / len(tr_dl), 5),
                            "val_f1": round(vf1, 5),
                            "epoch_seconds": round(time.perf_counter() - t_ep, 2)})
            print(f"  epoch {ep}: loss={tot / len(tr_dl):.4f} val F1={vf1:.4f}")
            if vf1 > best_f1:
                best_f1 = vf1
                best_state = {k: v.detach().cpu().clone() for k, v in model.state_dict().items()}
    model.load_state_dict(best_state)

    with ResourceTracker() as rt_inf:
        y_score = predict(model, te_dl, device, fp16)
    y_pred = (y_score >= 0.5).astype(int)

    path = C.MODELS / f"{name}__{variant}__seed{seed}"
    model.save_pretrained(path)
    tok.save_pretrained(path)

    res = {
        "model": name, "level": "transformer", "variant": variant, "seed": seed,
        "hyperparams": P, "history": history, "best_val_f1": round(best_f1, 5),
        "test": classification_metrics(yte, y_pred, y_score),
        "n_train": len(ytr), "truncated_share_train": round(trunc_share, 4),
        "resources": {
            "prep_seconds": prep_s,
            "train": rt_train.result,
            "inference": {**rt_inf.result,
                          "ms_per_sample": round(1000 * rt_inf.result["seconds"] / len(yte), 4)},
        },
        "complexity": {"n_params": int(sum(p.numel() for p in model.parameters())),
                       "model_size_mb": path_size_mb(path), "needs_gpu": True},
        "device": device_info(),
    }
    save_run(res)
    save_predictions(name, variant, seed, ids_te, yte, y_pred, y_score)
    del model
    if device.type == "cuda":
        torch.cuda.empty_cache()


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--variant", choices=C.VARIANTS, default="clean")
    ap.add_argument("--seeds", nargs="+", type=int, default=C.SEEDS)
    ap.add_argument("--n-train", type=int, default=None)
    ap.add_argument("--model", default=None, help="назва моделі на HF Hub або локальна папка")
    ap.add_argument("--batch-size", type=int, default=None)
    ap.add_argument("--grad-accum", type=int, default=None)
    ap.add_argument("--epochs", type=int, default=None)
    ap.add_argument("--max-len", type=int, default=None)
    a = ap.parse_args()

    P = dict(C.TRANSFORMER)
    for k, v in {"model_name": a.model, "batch_size": a.batch_size, "grad_accum": a.grad_accum,
                 "epochs": a.epochs, "max_len": a.max_len}.items():
        if v is not None:
            P[k] = v
    C.MODELS.mkdir(parents=True, exist_ok=True)
    for s in a.seeds:
        run(a.variant, s, a.n_train, P)


if __name__ == "__main__":
    main()
