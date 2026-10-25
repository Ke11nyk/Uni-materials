"""Зведення всіх запусків: єдина таблиця якість + час + пам'ять + складність,
графіки та аналіз помилок

Вихід (results/):
  summary.csv / summary.md      — головна таблиця для звіту (mean ± std)
  tradeoff.md                   — скільки F1 додала модель відносно LogReg і якою ціною
  raw_vs_clean.md               — падіння якості після прибирання артефактів
  plots/*.png                   — графіки
  errors_<variant>.csv          — приклади помилок + перетин помилок між моделями
"""
import json
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

from . import config as C

ORDER = ["logreg", "linsvc", "bilstm", "distilbert"]
LEVEL_NAME = {"classical": "Classical ML", "deep_learning": "Deep Learning",
              "transformer": "Transformer"}
VARIANT_COLOR = {"raw": "#2a78d6", "clean": "#eb6834"}
VARIANT_MARKER = {"raw": "o", "clean": "s"}
INK, MUTED, GRID = "#1f1f1e", "#6b6a63", "#e4e3dc"

plt.rcParams.update({
    "figure.dpi": 130, "savefig.dpi": 160, "font.size": 10,
    "axes.edgecolor": MUTED, "axes.labelcolor": INK, "xtick.color": MUTED,
    "ytick.color": MUTED, "axes.spines.top": False, "axes.spines.right": False,
    "axes.grid": True, "grid.color": GRID, "grid.linewidth": 0.8, "axes.axisbelow": True,
})


def load_runs() -> pd.DataFrame:
    rows = []
    for p in sorted(C.RUNS.glob("*.json")):
        r = json.loads(p.read_text(encoding="utf-8"))
        t, res, cx = r["test"], r["resources"], r["complexity"]
        rows.append({
            "model": r["model"], "level": r["level"], "variant": r["variant"], "seed": r["seed"],
            "accuracy": t["accuracy"], "precision": t["precision"], "recall": t["recall"],
            "f1": t["f1"], "f1_macro": t["f1_macro"], "roc_auc": t.get("roc_auc"),
            "cv_f1_mean": (r.get("cv") or {}).get("f1_mean"),
            "cv_f1_std": (r.get("cv") or {}).get("f1_std"),
            "prep_s": res.get("prep_seconds", 0.0), "train_s": res["train"]["seconds"],
            "infer_ms": res["inference"]["ms_per_sample"],
            "ram_mb": res["train"]["peak_ram_mb"],
            "vram_mb": res["train"].get("peak_vram_alloc_mb", 0.0),
            "params": cx["n_params"], "size_mb": cx["model_size_mb"],
            "n_train": r["n_train"], "cm": t["confusion_matrix"],
        })
    if not rows:
        raise SystemExit("Немає результатів у results/runs. Спочатку навчи моделі.")
    return pd.DataFrame(rows)


def model_order(models):
    models = set(models)
    return [m for m in ORDER if m in models] + sorted(set(models) - set(ORDER))


def aggregate(df: pd.DataFrame) -> pd.DataFrame:
    g = df.groupby(["model", "variant"])
    agg = g.agg(level=("level", "first"), runs=("seed", "nunique"),
                f1_mean=("f1", "mean"), f1_std=("f1", "std"),
                acc=("accuracy", "mean"), precision=("precision", "mean"),
                recall=("recall", "mean"), f1_macro=("f1_macro", "mean"),
                roc_auc=("roc_auc", "mean"), cv_f1_mean=("cv_f1_mean", "first"),
                cv_f1_std=("cv_f1_std", "first"), prep_s=("prep_s", "mean"),
                train_s=("train_s", "mean"), infer_ms=("infer_ms", "mean"),
                ram_mb=("ram_mb", "max"), vram_mb=("vram_mb", "max"),
                params=("params", "first"), size_mb=("size_mb", "first"),
                n_train=("n_train", "first")).reset_index()
    # стабільність: для classical — std по CV-фолдах, для решти — std по seeds
    agg["stab_std"] = np.where(agg["runs"] > 1, agg["f1_std"], agg["cv_f1_std"])
    agg["stab_source"] = np.where(agg["runs"] > 1, "seeds",
                                  np.where(agg["cv_f1_std"].notna(), "cv folds", "—"))
    agg["_o"] = agg["model"].map({m: i for i, m in enumerate(model_order(agg["model"]))})
    agg["_v"] = agg["variant"].map({v: i for i, v in enumerate(C.VARIANTS)})
    return agg.sort_values(["_v", "_o"]).drop(columns=["_o", "_v"]).reset_index(drop=True)


def fmt_pm(m, s):
    return f"{m:.4f}" if pd.isna(s) else f"{m:.4f} ± {s:.4f}"


def human_params(n):
    return f"{n / 1e6:.1f}M" if n >= 1e6 else f"{n / 1e3:.0f}K"


def write_tables(agg: pd.DataFrame):
    agg.to_csv(C.RESULTS / "summary.csv", index=False)
    t = pd.DataFrame({
        "Модель": agg["model"], "Рівень": agg["level"].map(LEVEL_NAME), "Дані": agg["variant"],
        "F1 (fake)": [fmt_pm(m, s) for m, s in zip(agg["f1_mean"], agg["stab_std"])],
        "± з": agg["stab_source"], "Accuracy": agg["acc"].map("{:.4f}".format),
        "ROC-AUC": agg["roc_auc"].map(lambda v: "—" if pd.isna(v) else f"{v:.4f}"),
        "Підгот., с": agg["prep_s"].map("{:.1f}".format),
        "Навч., с": agg["train_s"].map("{:.1f}".format),
        "Inference, мс/прикл.": agg["infer_ms"].map("{:.3f}".format),
        "RAM пік, МБ": agg["ram_mb"].map("{:.0f}".format),
        "VRAM пік, МБ": agg["vram_mb"].map(lambda v: "—" if not v else f"{v:.0f}"),
        "Параметри": agg["params"].map(human_params),
        "На диску, МБ": agg["size_mb"].map("{:.1f}".format),
    })
    (C.RESULTS / "summary.md").write_text(t.to_markdown(index=False), encoding="utf-8")

    # trade-off відносно LogReg на тих самих даних
    lines = []
    for v in C.VARIANTS:
        sub = agg[agg["variant"] == v]
        base = sub[sub["model"] == "logreg"]
        if base.empty:
            continue
        b = base.iloc[0]
        lines.append(f"\n### Дані: {v} (база — logreg)\n")
        lines.append("| Модель | ΔF1, п.п. | Час навчання, × | Inference, × | Параметри, × |")
        lines.append("|---|---|---|---|---|")
        for _, r in sub.iterrows():
            lines.append(
                f"| {r['model']} | {100 * (r['f1_mean'] - b['f1_mean']):+.2f} | "
                f"{r['train_s'] / max(b['train_s'], 1e-9):.1f} | "
                f"{r['infer_ms'] / max(b['infer_ms'], 1e-9):.1f} | "
                f"{r['params'] / max(b['params'], 1):.1f} |")
    (C.RESULTS / "tradeoff.md").write_text("\n".join(lines).strip() + "\n", encoding="utf-8")

    # raw vs clean
    p = agg.pivot(index="model", columns="variant", values="f1_mean")
    if set(C.VARIANTS) <= set(p.columns):
        p = p.loc[model_order(p.index)]
        rows = ["| Модель | F1 raw | F1 clean | Падіння, п.п. |", "|---|---|---|---|"]
        for m, r in p.iterrows():
            rows.append(f"| {m} | {r['raw']:.4f} | {r['clean']:.4f} | "
                        f"{100 * (r['raw'] - r['clean']):+.2f} |")
        (C.RESULTS / "raw_vs_clean.md").write_text("\n".join(rows) + "\n", encoding="utf-8")
    print((C.RESULTS / "summary.md").read_text(encoding="utf-8"))


# ---------------- графіки ----------------
def plot_f1(agg):
    models = model_order(agg["model"].unique())
    variants = [v for v in C.VARIANTS if v in agg["variant"].values]
    x = np.arange(len(models))
    w = 0.8 / len(variants)
    fig, ax = plt.subplots(figsize=(7.5, 4))
    lo = 1.0
    for i, v in enumerate(variants):
        sub = agg[agg["variant"] == v].set_index("model").reindex(models)
        vals, err = sub["f1_mean"].to_numpy(), sub["stab_std"].fillna(0).to_numpy()
        ax.bar(x + (i - (len(variants) - 1) / 2) * w, vals, w * 0.92, yerr=err,
               color=VARIANT_COLOR.get(v), label=v, capsize=3,
               error_kw={"ecolor": INK, "elinewidth": 1})
        lo = min(lo, np.nanmin(vals - err))
    ax.set_xticks(x, models)
    ax.set_ylabel("F1 (fake) на test")
    ax.set_ylim(max(0.0, lo - 0.03), 1.0)
    ax.set_title("Якість моделей: сирі дані vs очищені від артефактів", loc="left", color=INK)
    ax.legend(title="Дані", frameon=False)
    fig.tight_layout()
    fig.savefig(C.PLOTS / "f1_by_model.png")
    plt.close(fig)


def plot_tradeoff(agg):
    """F1 проти часу навчанням — графік про ціну якості"""
    fig, ax = plt.subplots(figsize=(7.5, 4.2))
    variants = [v for v in C.VARIANTS if v in agg["variant"].values]
    for vi, v in enumerate(variants):
        sub = agg[agg["variant"] == v]
        ax.errorbar(sub["train_s"], sub["f1_mean"], yerr=sub["stab_std"].fillna(0),
                    fmt=VARIANT_MARKER.get(v, "o"), ms=8, color=VARIANT_COLOR.get(v),
                    label=v, capsize=3, mec="white", mew=1.5)
        if v != variants[-1]:
            continue   # модель підписуємо один раз; варіант видно з кольору й маркера
        for k, (_, r) in enumerate(sub.iterrows()):
            ax.annotate(r["model"], (r["train_s"], r["f1_mean"]),
                        xytext=(8, 8 - 12 * (k % 2)), textcoords="offset points",
                        fontsize=8.5, color=INK)
    ax.set_xscale("log")
    ax.set_xlabel("Час навчання, с (лог. шкала)")
    ax.set_ylabel("F1 (fake) на test")
    ax.set_title("Ціна якості: F1 проти часу навчання", loc="left", color=INK)
    ax.legend(title="Дані", frameon=False)
    fig.tight_layout()
    fig.savefig(C.PLOTS / "f1_vs_train_time.png")
    plt.close(fig)


def plot_resources(agg):
    sub = agg[agg["variant"] == agg["variant"].iloc[-1]].set_index("model")
    sub = sub.reindex(model_order(sub.index))
    panels = [("train_s", "Навчання, с"), ("infer_ms", "Inference, мс/приклад"),
              ("ram_mb", "Пік RAM, МБ"), ("vram_mb", "Пік VRAM, МБ"),
              ("params", "Параметри"), ("size_mb", "Розмір на диску, МБ")]
    if not sub["vram_mb"].fillna(0).any():      # навчання без GPU -> панель VRAM порожня
        panels.remove(("vram_mb", "Пік VRAM, МБ"))
    ncol = 3
    nrow = int(np.ceil(len(panels) / ncol))
    fig, axes = plt.subplots(nrow, ncol, figsize=(10, 2.75 * nrow))
    for ax in axes.ravel()[len(panels):]:
        ax.set_visible(False)
    for ax, (col, title) in zip(axes.ravel(), panels):
        vals = sub[col].fillna(0).to_numpy(dtype=float)
        ax.barh(sub.index, vals, color="#2a78d6", height=0.6)
        ax.set_title(title, loc="left", fontsize=10, color=INK)
        ax.invert_yaxis()
        if vals.max() > 0 and vals.max() / max(vals[vals > 0].min(), 1e-9) > 100:
            ax.set_xscale("log")
        ax.grid(axis="y", visible=False)
    fig.suptitle(f"Ресурси (дані: {sub['variant'].iloc[0]})", x=0.01, ha="left", color=INK)
    fig.tight_layout()
    fig.savefig(C.PLOTS / "resources.png")
    plt.close(fig)


def plot_confusion(df):
    for v in [v for v in C.VARIANTS if v in df["variant"].values]:
        sub = df[(df["variant"] == v)].sort_values("seed").groupby("model").first()
        sub = sub.reindex(model_order(sub.index))
        n = len(sub)
        fig, axes = plt.subplots(1, n, figsize=(2.9 * n, 2.9))
        axes = np.atleast_1d(axes)
        for ax, (m, r) in zip(axes, sub.iterrows()):
            cm = np.array(r["cm"])
            ax.imshow(cm, cmap="Blues")
            for (i, j), val in np.ndenumerate(cm):
                ax.text(j, i, str(val), ha="center", va="center",
                        color="white" if val > cm.max() / 2 else INK, fontsize=10)
            ax.set_xticks([0, 1], ["real", "fake"])
            ax.set_yticks([0, 1], ["real", "fake"])
            ax.set_xlabel("Передбачено")
            ax.set_title(m, color=INK)
            ax.grid(False)
        axes[0].set_ylabel("Істина")
        fig.suptitle(f"Confusion matrix, test ({v})", x=0.01, ha="left", color=INK)
        fig.tight_layout()
        fig.savefig(C.PLOTS / f"confusion_{v}.png")
        plt.close(fig)


# ---------------- аналіз помилок ----------------
def error_analysis():
    if not C.PREPARED.exists():
        return
    texts = pd.read_parquet(C.PREPARED)
    for v in C.VARIANTS:
        files = sorted(C.PREDS.glob(f"*__{v}__seed{C.SEED}.csv"))
        if len(files) < 2:
            continue
        merged = None
        for f in files:
            m = f.name.split("__")[0]
            p = pd.read_csv(f).rename(columns={"y_pred": f"pred_{m}", "score": f"score_{m}"})
            merged = p if merged is None else merged.merge(
                p.drop(columns="y_true"), on="id")
        models = model_order([c[5:] for c in merged.columns if c.startswith("pred_")])
        wrong = pd.DataFrame({m: merged[f"pred_{m}"] != merged["y_true"] for m in models})

        # перетин помилок: скільки помилок спільні, а скільки унікальні
        summary = {"variant": v, "n_test": len(merged),
                   "wrong_by_all": int(wrong.all(axis=1).sum()),
                   "wrong_by_any": int(wrong.any(axis=1).sum())}
        for m in models:
            others = [o for o in models if o != m]
            summary[f"only_{m}_wrong"] = int((wrong[m] & ~wrong[others].any(axis=1)).sum())
        (C.RESULTS / f"error_overlap_{v}.json").write_text(
            json.dumps(summary, ensure_ascii=False, indent=2), encoding="utf-8")

        merged["n_wrong"] = wrong.sum(axis=1)
        merged = merged.merge(texts[["id", f"text_{v}"]], on="id")
        merged["snippet"] = merged[f"text_{v}"].str.slice(0, 400)
        merged["words"] = merged[f"text_{v}"].str.split().str.len()
        cols = ["id", "y_true", "n_wrong", "words"] + \
               [f"pred_{m}" for m in models] + [f"score_{m}" for m in models] + ["snippet"]
        ex = merged[merged["n_wrong"] > 0].sort_values("n_wrong", ascending=False)[cols]
        ex.head(200).to_csv(C.RESULTS / f"errors_{v}.csv", index=False, encoding="utf-8-sig")
        print(f"[errors {v}] {summary}")


def main():
    C.PLOTS.mkdir(parents=True, exist_ok=True)
    df = load_runs()
    agg = aggregate(df)
    write_tables(agg)
    plot_f1(agg)
    plot_tradeoff(agg)
    plot_resources(agg)
    plot_confusion(df)
    error_analysis()
    print(f"\nГотово: {C.RESULTS}")


if __name__ == "__main__":
    main()
