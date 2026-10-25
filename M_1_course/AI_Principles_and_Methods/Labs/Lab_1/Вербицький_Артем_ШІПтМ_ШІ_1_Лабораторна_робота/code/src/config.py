"""Єдиний протокол експерименту"""
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DATA_DIR = ROOT / "data"
RAW_CSV = DATA_DIR / "WELFake_Dataset.csv"
PREPARED = DATA_DIR / "welfake_prepared.parquet"    # результат prepare_data.py
RESULTS = ROOT / "results"
RUNS = RESULTS / "runs"           # JSON з метриками/ресурсами кожного запуску
PREDS = RESULTS / "predictions"   # передбачення на test для аналізу помилок
PLOTS = RESULTS / "plots"
MODELS = ROOT / "models"

# ---- Протокол ----
SEED = 42
SEEDS = [42, 43, 44]      # seeds для повторних запусків DL/transformer
VAL_SIZE = 0.15
TEST_SIZE = 0.15          
MIN_CHARS = 100           # коротші тексти викидаємо

FAKE_LABEL = 1

VARIANTS = ["raw", "clean"]

# ---- Рівень 1: classical ML ----
CLASSICAL = dict(
    max_features=100_000,
    ngram_range=(1, 2),
    min_df=3,
    max_df=0.9,
    sublinear_tf=True,
    C_grid=[0.1, 1.0, 10.0, 100.0],   # підбір на validation
    cv_folds=5,                # CV на train
)

# ---- Рівень 2: BiLSTM ----
BILSTM = dict(
    vocab_size=50_000,
    max_len=400,
    emb_dim=128,
    hidden=128,
    dropout=0.3,
    batch_size=64,
    epochs=6,
    lr=1e-3,
    patience=2,
)

# ---- Рівень 3: Transformer ----
TRANSFORMER = dict(
    model_name="distilbert-base-uncased",
    max_len=256,
    batch_size=16,
    grad_accum=1,
    epochs=2,
    lr=2e-5,
    weight_decay=0.01,
    warmup_ratio=0.06,
    fp16=True,
)
