"""Завантаження спліту, метрики, заміри ресурсів, збереження"""
import json
import os
import random
import threading
import time
from pathlib import Path

import numpy as np
import pandas as pd
import psutil
from sklearn.metrics import (accuracy_score, average_precision_score, confusion_matrix,
                             f1_score, precision_score, recall_score, roc_auc_score)

from . import config as C


# ---------------- дані ----------------
def load_split(variant: str):
    """Повертає dict split -> (texts: list[str], y: np.ndarray, ids: np.ndarray)."""
    if variant not in C.VARIANTS:
        raise ValueError(f"variant має бути одним з {C.VARIANTS}")
    if not C.PREPARED.exists():
        raise SystemExit("Спочатку запусти: python -m src.prepare_data")
    df = pd.read_parquet(C.PREPARED)
    col = f"text_{variant}"
    out = {}
    for s in ["train", "val", "test"]:
        part = df[df["split"] == s]
        out[s] = (part[col].tolist(), part["y"].to_numpy(), part["id"].to_numpy())
    return out


def subsample(texts, y, ids, n, seed):
    """Стратифікована підвибірка train (для швидких прогонів)"""
    if not n or n >= len(y):
        return texts, y, ids
    from sklearn.model_selection import train_test_split
    idx = np.arange(len(y))
    keep, _ = train_test_split(idx, train_size=n, stratify=y, random_state=seed)
    keep = np.sort(keep)
    return [texts[i] for i in keep], y[keep], ids[keep]


def set_seed(seed: int):
    random.seed(seed)
    np.random.seed(seed)
    os.environ["PYTHONHASHSEED"] = str(seed)
    try:
        import torch
        torch.manual_seed(seed)
        torch.cuda.manual_seed_all(seed)
    except ImportError:
        pass


# ---------------- метрики ----------------
def classification_metrics(y_true, y_pred, y_score=None) -> dict:
    """Позитивний клас = fake (1)"""
    m = {
        "accuracy": accuracy_score(y_true, y_pred),
        "precision": precision_score(y_true, y_pred, zero_division=0),
        "recall": recall_score(y_true, y_pred, zero_division=0),
        "f1": f1_score(y_true, y_pred, zero_division=0),
        "f1_macro": f1_score(y_true, y_pred, average="macro", zero_division=0),
        "confusion_matrix": confusion_matrix(y_true, y_pred, labels=[0, 1]).tolist(),
    }
    if y_score is not None and len(np.unique(y_true)) == 2:
        m["roc_auc"] = roc_auc_score(y_true, y_score)
        m["pr_auc"] = average_precision_score(y_true, y_score)
    return {k: (round(float(v), 5) if isinstance(v, (float, np.floating)) else v)
            for k, v in m.items()}


# ---------------- ресурси ----------------
class ResourceTracker:
    """Міряє wall-time, піковий RAM процесу і піковий VRAM

    with ResourceTracker() as rt:
        train(...)
    rt.result -> {"seconds", "peak_ram_mb", "peak_vram_alloc_mb", "peak_vram_reserved_mb"}
    """

    def __init__(self, interval: float = 0.1):
        self.interval = interval
        self.proc = psutil.Process()
        self.result = {}

    def _sample(self):
        while not self._stop.is_set():
            try:
                rss = self.proc.memory_info().rss
                self._peak = max(self._peak, rss)
            except psutil.Error:
                pass
            self._stop.wait(self.interval)

    def __enter__(self):
        self._cuda = False
        try:
            import torch
            if torch.cuda.is_available():
                self._cuda = True
                torch.cuda.synchronize()
                torch.cuda.reset_peak_memory_stats()
        except ImportError:
            pass
        self._peak = self.proc.memory_info().rss
        self._stop = threading.Event()
        self._thr = threading.Thread(target=self._sample, daemon=True)
        self._thr.start()
        self._t0 = time.perf_counter()
        return self

    def __exit__(self, *exc):
        if self._cuda:
            import torch
            torch.cuda.synchronize()
        dt = time.perf_counter() - self._t0
        self._stop.set()
        self._thr.join()
        self.result = {"seconds": round(dt, 3), "peak_ram_mb": round(self._peak / 2**20, 1)}
        if self._cuda:
            import torch
            self.result["peak_vram_alloc_mb"] = round(torch.cuda.max_memory_allocated() / 2**20, 1)
            self.result["peak_vram_reserved_mb"] = round(torch.cuda.max_memory_reserved() / 2**20, 1)
        return False


def path_size_mb(p: Path) -> float:
    p = Path(p)
    if p.is_file():
        return round(p.stat().st_size / 2**20, 2)
    return round(sum(f.stat().st_size for f in p.rglob("*") if f.is_file()) / 2**20, 2)


def device_info() -> dict:
    info = {"cpu_count": psutil.cpu_count(logical=True),
            "ram_total_gb": round(psutil.virtual_memory().total / 2**30, 1)}
    try:
        import torch
        info["torch"] = torch.__version__
        info["cuda"] = torch.cuda.is_available()
        if info["cuda"]:
            info["gpu"] = torch.cuda.get_device_name(0)
            info["vram_total_gb"] = round(torch.cuda.get_device_properties(0).total_memory / 2**30, 1)
    except ImportError:
        info["cuda"] = False
    return info


# ---------------- збереження ----------------
def run_name(model: str, variant: str, seed) -> str:
    return f"{model}__{variant}__seed{seed}"


def save_run(result: dict):
    C.RUNS.mkdir(parents=True, exist_ok=True)
    name = run_name(result["model"], result["variant"], result["seed"])
    with open(C.RUNS / f"{name}.json", "w", encoding="utf-8") as f:
        json.dump(result, f, ensure_ascii=False, indent=2)
    t = result["test"]
    print(f"[{name}] test F1={t['f1']:.4f} acc={t['accuracy']:.4f} "
          f"train={result['resources']['train']['seconds']:.1f}s")


def save_predictions(model, variant, seed, ids, y_true, y_pred, y_score):
    C.PREDS.mkdir(parents=True, exist_ok=True)
    pd.DataFrame({"id": ids, "y_true": y_true, "y_pred": y_pred,
                  "score": np.asarray(y_score, dtype=float)}).to_csv(
        C.PREDS / f"{run_name(model, variant, seed)}.csv", index=False)
