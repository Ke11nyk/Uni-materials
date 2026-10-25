"""Рівень 2 — Deep Learning: BiLSTM з ембедингами, навченими з нуля

Запуск:  python -m src.train_bilstm --variant clean
         python -m src.train_bilstm --variant clean --seeds 42 --n-train 10000   # швидкий тест

Протокол:
  * Словник будується лише з train (test-слова поза словником -> <unk>)
  * Early stopping і вибір найкращої епохи — за val F1
  * Стабільність: кілька seeds (config.SEEDS)
"""
import argparse
import re
import time
from collections import Counter

import numpy as np
import torch
import torch.nn as nn
from sklearn.metrics import f1_score
from torch.utils.data import DataLoader, TensorDataset

from . import config as C
from .common import (ResourceTracker, classification_metrics, device_info, load_split,
                     path_size_mb, save_predictions, save_run, set_seed, subsample)

P = C.BILSTM
TOKEN_RX = re.compile(r"[a-z0-9']+")
PAD, UNK = 0, 1


def tokenize(s: str):
    return TOKEN_RX.findall(s.lower())


def build_vocab(texts, size):
    cnt = Counter()
    for t in texts:
        cnt.update(tokenize(t))
    itos = ["<pad>", "<unk>"] + [w for w, _ in cnt.most_common(size - 2)]
    return {w: i for i, w in enumerate(itos)}


def encode(texts, vocab, max_len):
    ids = np.zeros((len(texts), max_len), dtype=np.int64)
    lens = np.zeros(len(texts), dtype=np.int64)
    for i, t in enumerate(texts):
        toks = [vocab.get(w, UNK) for w in tokenize(t)[:max_len]] or [UNK]
        ids[i, :len(toks)] = toks
        lens[i] = len(toks)
    return torch.from_numpy(ids), torch.from_numpy(lens)


class BiLSTMClassifier(nn.Module):
    def __init__(self, vocab_size, emb_dim, hidden, dropout):
        super().__init__()
        self.emb = nn.Embedding(vocab_size, emb_dim, padding_idx=PAD)
        self.lstm = nn.LSTM(emb_dim, hidden, batch_first=True, bidirectional=True)
        self.drop = nn.Dropout(dropout)
        self.fc = nn.Linear(4 * hidden, 1)   # [max-pool ; mean-pool] по часу

    def forward(self, x, lens):
        h = self.drop(self.emb(x))
        packed = nn.utils.rnn.pack_padded_sequence(h, lens.cpu(), batch_first=True,
                                                   enforce_sorted=False)
        out, _ = self.lstm(packed)
        out, _ = nn.utils.rnn.pad_packed_sequence(out, batch_first=True,
                                                  total_length=x.size(1))
        mask = (x != PAD).unsqueeze(-1).to(out.dtype)
        maxp = out.masked_fill(mask == 0, -1e4).max(1).values
        meanp = (out * mask).sum(1) / mask.sum(1).clamp(min=1)
        return self.fc(self.drop(torch.cat([maxp, meanp], 1))).squeeze(-1)


@torch.no_grad()
def predict(model, ids, lens, device, bs=256):
    model.eval()
    probs = []
    for i in range(0, len(ids), bs):
        x, l = ids[i:i + bs].to(device), lens[i:i + bs]
        with torch.autocast(device_type=device.type, enabled=device.type == "cuda"):
            logits = model(x, l)
        probs.append(torch.sigmoid(logits.float()).cpu())
    return torch.cat(probs).numpy()


def run(variant: str, seed: int, n_train: int | None):
    set_seed(seed)
    device = torch.device("cuda" if torch.cuda.is_available() else "cpu")
    data = load_split(variant)
    Xtr, ytr, _ = subsample(*data["train"], n_train, C.SEED)
    Xva, yva, _ = data["val"]
    Xte, yte, ids_te = data["test"]

    # підготовка: словник + кодування (час рахуємо окремо від навчання)
    t0 = time.perf_counter()
    vocab = build_vocab(Xtr, P["vocab_size"])
    tr = encode(Xtr, vocab, P["max_len"])
    va = encode(Xva, vocab, P["max_len"])
    te = encode(Xte, vocab, P["max_len"])
    prep_s = round(time.perf_counter() - t0, 2)

    g = torch.Generator().manual_seed(seed)
    loader = DataLoader(TensorDataset(*tr, torch.tensor(ytr, dtype=torch.float32)),
                        batch_size=P["batch_size"], shuffle=True, generator=g)
    model = BiLSTMClassifier(len(vocab), P["emb_dim"], P["hidden"], P["dropout"]).to(device)
    opt = torch.optim.Adam(model.parameters(), lr=P["lr"])
    loss_fn = nn.BCEWithLogitsLoss()
    scaler = torch.amp.GradScaler(enabled=device.type == "cuda")

    history, best_f1, best_state, bad = [], -1.0, None, 0
    with ResourceTracker() as rt_train:
        for ep in range(1, P["epochs"] + 1):
            model.train()
            t_ep, tot = time.perf_counter(), 0.0
            for x, l, yb in loader:
                x, yb = x.to(device), yb.to(device)
                opt.zero_grad(set_to_none=True)
                with torch.autocast(device_type=device.type, enabled=device.type == "cuda"):
                    loss = loss_fn(model(x, l).float(), yb)
                scaler.scale(loss).backward()
                scaler.unscale_(opt)
                nn.utils.clip_grad_norm_(model.parameters(), 1.0)
                scaler.step(opt)
                scaler.update()
                tot += loss.item() * len(yb)
            vf1 = float(f1_score(yva, predict(model, *va, device) >= 0.5))
            history.append({"epoch": ep, "train_loss": round(tot / len(ytr), 5),
                            "val_f1": round(vf1, 5),
                            "epoch_seconds": round(time.perf_counter() - t_ep, 2)})
            print(f"  epoch {ep}: loss={tot / len(ytr):.4f} val F1={vf1:.4f}")
            if vf1 > best_f1:
                best_f1, bad = vf1, 0
                best_state = {k: v.detach().cpu().clone() for k, v in model.state_dict().items()}
            else:
                bad += 1
                if bad >= P["patience"]:
                    print("  early stopping")
                    break
    model.load_state_dict(best_state)

    with ResourceTracker() as rt_inf:
        y_score = predict(model, *te, device)
    y_pred = (y_score >= 0.5).astype(int)

    C.MODELS.mkdir(parents=True, exist_ok=True)
    path = C.MODELS / f"bilstm__{variant}__seed{seed}.pt"
    torch.save(model.state_dict(), path)
    n_params = sum(p.numel() for p in model.parameters())

    res = {
        "model": "bilstm", "level": "deep_learning", "variant": variant, "seed": seed,
        "hyperparams": P, "history": history, "best_val_f1": round(best_f1, 5),
        "test": classification_metrics(yte, y_pred, y_score),
        "n_train": len(ytr),
        "resources": {
            "prep_seconds": prep_s,
            "train": rt_train.result,
            "inference": {**rt_inf.result,
                          "ms_per_sample": round(1000 * rt_inf.result["seconds"] / len(yte), 4)},
        },
        "complexity": {"n_params": int(n_params),
                       "n_params_embedding": int(model.emb.weight.numel()),
                       "vocab_size": len(vocab), "model_size_mb": path_size_mb(path),
                       "needs_gpu": "бажано"},
        "device": device_info(),
    }
    save_run(res)
    save_predictions("bilstm", variant, seed, ids_te, yte, y_pred, y_score)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--variant", choices=C.VARIANTS, default="clean")
    ap.add_argument("--seeds", nargs="+", type=int, default=C.SEEDS)
    ap.add_argument("--n-train", type=int, default=None)
    a = ap.parse_args()
    for s in a.seeds:
        run(a.variant, s, a.n_train)


if __name__ == "__main__":
    main()
