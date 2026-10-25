"""Чистка артефактів джерел, дедуплікація, фіксований спліт

Результат: data/welfake_prepared.parquet з колонками
  id, y (1 = fake, 0 = real), text_raw, text_clean, split (train/val/test)
  і results/data_stats.json зі статистикою
"""
import json
import re

import numpy as np
import pandas as pd
from sklearn.model_selection import train_test_split

from . import config as C

# Артефакти, що виказують джерело, а не правдивість змісту
DATELINE = re.compile(r"^\s*[A-Z][A-Za-z .,'/&-]{0,80}\(\s*Reuters\s*\)\s*[-–—]?\s*")

ARTIFACT_PATTERNS = [
    (r"\(\s*Reuters\s*\)", re.I),
    (r"\bReuters\b", re.I),
    # підписи до фото, типові для фейкової частини
    (r"Featured image[^\n]{0,120}", re.I),
    (r"\b(Photo|Image|Screenshot|Video)\s+(by|via|credit|courtesy of)\b[^\n.]{0,80}", re.I),
    # посилання, хендли, вбудовані твіти
    (r"https?://\S+|www\.\S+|pic\.twitter\.com/\S+|\S+\.(com|org|net)/\S*", re.I),
    (r"@\w+", 0),
    (r"\b(21st Century Wire|21WIRE)\b", re.I),
    # теги у заголовках фейкових сайтів: (VIDEO), [TWEETS], WATCH:
    (r"[\(\[]\s*(VIDEOS?|TWEETS?|IMAGES?|DETAILS|AUDIO|WATCH|BREAKING)\s*[\)\]]", re.I),
    (r"^\s*(WATCH|BREAKING|JUST IN|BOOM)\s*[:!-]", re.I | re.M),
    # --- v2: артефакти, знайдені через top-ознаки LogReg (train) ---
    (r"\b(Breitbart( News)?|(The )?New York Times|NYTimes)\b", re.I),
    (r"\bFollow\s+[^.\n]{0,60}?\bon\s+(Twitter|Facebook|Instagram)\b", re.I),
    (r"pic\s*\.?\s*twitter\s*\.?\s*com\S*", re.I),
    (r"\b(Read more|Continue reading|(Click here )?for (the )?entire story)\b[^\n]{0,120}", re.I),
    (r"\bSOURCE\s*:[^\n]{0,100}", re.I),
        # --- v3: залишки посилань, вбудованих твітів і підписів (знайдено через peek на train) ---
    (r"\bpic\s*\.\s*twitter\s*\.?(\s*com\S*)?", re.I),
    (r"\bPic\s+(via|by|credit)\b[^\n.]{0,60}", re.I),
    (r"\bhttps?\s*:\s*(//\S*)?\s*\.?", re.I),
    (r"(You can\s*,?\s*)?(on Twitter at\s*,?\s*)?or email (him|her|them|the author|me)\b[^\n]{0,60}", re.I),
    (r"[—–]\s*[^—–\n()]{1,60}\(\s*\)\s*[A-Z][a-z]+\.?\s+\d{1,2},\s*\d{4},?", 0),
    (r"\(\s*\)\s*([A-Z][a-z]+\.?\s+\d{1,2},\s*\d{4},?)?", 0),
]
_COMPILED = [re.compile(p, f) for p, f in ARTIFACT_PATTERNS]
_WS = re.compile(r"\s+")


def clean_text(s: str, body: bool = False) -> str:
    if body:
        s = DATELINE.sub(" ", s)
    for rx in _COMPILED:
        s = rx.sub(" ", s)
    return _WS.sub(" ", s).strip()


def norm_key(s: str) -> str:
    """Ключ для пошуку дублікатів: нижній регістр, лише літери/цифри."""
    return re.sub(r"[\W_]+", " ", s.lower()).strip()


def load_raw() -> pd.DataFrame:
    if not C.RAW_CSV.exists():
        raise SystemExit(
            f"Не знайдено {C.RAW_CSV}.\nЗавантаж WELFake_Dataset.csv "
            "(Kaggle: saurabhshahane/fake-news-classification або Zenodo 4561253) "
            "і поклади у папку data/."
        )
    df = pd.read_csv(C.RAW_CSV)
    df = df.drop(columns=[c for c in df.columns if c.lower().startswith("unnamed")])
    missing = {"title", "text", "label"} - set(df.columns)
    if missing:
        raise SystemExit(f"У CSV немає колонок {missing}. Є: {list(df.columns)}")
    return df


def label_sanity_check(df: pd.DataFrame) -> dict:
    """Частка текстів з 'Reuters' у кожному класі. Real-клас має бути ~99%."""
    has = df["text"].fillna("").str.contains(r"\(Reuters\)", case=False, regex=True)
    share = has.groupby(df["label"]).mean().round(4).to_dict()
    real_label = max(share, key=share.get)
    ok = real_label != C.FAKE_LABEL
    print(f"[check] частка '(Reuters)' за мітками: {share}")
    if not ok:
        print("!" * 70)
        print(f"! Схоже, мітка {C.FAKE_LABEL} — це REAL, а не FAKE.")
        print("! Зміни FAKE_LABEL у src/config.py і запусти prepare_data ще раз.")
        print("!" * 70)
    return {"reuters_share_by_label": {str(k): v for k, v in share.items()},
            "fake_label_consistent": bool(ok)}


def main():
    stats = {}
    df = load_raw()
    stats["raw_rows"] = len(df)
    stats["raw_label_counts"] = {str(k): int(v) for k, v in df["label"].value_counts().items()}
    stats["raw_missing"] = {c: int(df[c].isna().sum()) for c in ["title", "text"]}
    stats.update(label_sanity_check(df))

    df["title"] = df["title"].fillna("").astype(str)
    df["text"] = df["text"].fillna("").astype(str)
    df["y"] = (df["label"] == C.FAKE_LABEL).astype(int)

    df["text_raw"] = (df["title"] + ". " + df["text"]).str.strip()
    df["text_clean"] = (df["title"].map(clean_text) + ". " +
                        df["text"].map(lambda t: clean_text(t, body=True))).str.strip(" .")

    # порожні/занадто короткі тексти
    short = df["text_clean"].str.len() < C.MIN_CHARS
    stats["dropped_short"] = int(short.sum())
    df = df[~short].copy()

    # дублікати з протилежними мітками -> викидаємо всі копії (шум у розмітці)
    df["key"] = df["text_clean"].map(norm_key)
    n_labels = df.groupby("key")["y"].transform("nunique")
    stats["dropped_conflicting_label_dups"] = int((n_labels > 1).sum())
    df = df[n_labels == 1]

    # звичайні дублікати -> лишаємо першу копію
    dup = df.duplicated("key", keep="first")
    stats["dropped_duplicates"] = int(dup.sum())
    stats["duplicates_by_class"] = {
        "fake": int((dup & (df["y"] == 1)).sum()),
        "real": int((dup & (df["y"] == 0)).sum()),
    }
    df = df[~dup].drop(columns=["key"]).reset_index(drop=True)
    df["id"] = np.arange(len(df))

    # фіксований стратифікований спліт 70/15/15
    idx_trval, idx_test = train_test_split(
        df.index, test_size=C.TEST_SIZE, stratify=df["y"], random_state=C.SEED)
    idx_train, idx_val = train_test_split(
        idx_trval, test_size=C.VAL_SIZE / (1 - C.TEST_SIZE),
        stratify=df.loc[idx_trval, "y"], random_state=C.SEED)
    df["split"] = "train"
    df.loc[idx_val, "split"] = "val"
    df.loc[idx_test, "split"] = "test"

    # статистика
    stats["final_rows"] = len(df)
    stats["split_sizes"] = df["split"].value_counts().to_dict()
    stats["fake_share_by_split"] = df.groupby("split")["y"].mean().round(4).to_dict()
    words = df["text_clean"].str.split().str.len()
    stats["words_clean"] = {k: float(round(v, 1)) for k, v in words.describe(
        percentiles=[.5, .9, .99]).items()}
    stats["mean_words_by_class"] = {
        ("fake" if k else "real"): float(round(v, 1))
        for k, v in words.groupby(df["y"]).mean().items()}
    stats["reuters_in_raw_after_dedup"] = {
        ("fake" if k else "real"): float(round(v, 4)) for k, v in
        df["text_raw"].str.contains("reuters", case=False).groupby(df["y"]).mean().items()}
    stats["reuters_in_clean_after_dedup"] = float(
        df["text_clean"].str.contains("reuters", case=False).mean())

    C.DATA_DIR.mkdir(parents=True, exist_ok=True)
    C.RESULTS.mkdir(parents=True, exist_ok=True)
    df[["id", "y", "text_raw", "text_clean", "split"]].to_parquet(C.PREPARED, index=False)
    with open(C.RESULTS / "data_stats.json", "w", encoding="utf-8") as f:
        json.dump(stats, f, ensure_ascii=False, indent=2)

    print(json.dumps(stats, ensure_ascii=False, indent=2))
    print(f"\nЗбережено: {C.PREPARED}")


if __name__ == "__main__":
    main()
