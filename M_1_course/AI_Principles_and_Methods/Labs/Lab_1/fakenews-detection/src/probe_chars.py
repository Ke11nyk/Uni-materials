"""Чи пояснюються результати DistilBERT пунктуацією/форматуванням?
LogReg на символьних n-грамах (2–5) без нормалізації регістру — бачить усю типографіку
"""
import json
import time

import pandas as pd
from sklearn.feature_extraction.text import TfidfVectorizer
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import f1_score
from sklearn.pipeline import Pipeline

from . import config as C

df = pd.read_parquet(C.PREPARED)
tr, va, te = (df[df.split == s] for s in ["train", "val", "test"])
col = "text_clean"
best = None
for c in [1.0, 10.0]:
    t0 = time.perf_counter()
    pipe = Pipeline([
        ("tfidf", TfidfVectorizer(analyzer="char", ngram_range=(2, 5), lowercase=False,
                                  max_features=300_000, min_df=3, sublinear_tf=True)),
        ("clf", LogisticRegression(C=c, max_iter=2000, solver="liblinear")),
    ]).fit(tr[col], tr.y)
    vf1 = f1_score(va.y, pipe.predict(va[col]))
    print(f"char 2-5, C={c}: val F1={vf1:.4f} ({time.perf_counter() - t0:.0f}s)")
    if best is None or vf1 > best[0]:
        best = (vf1, c, pipe)

vf1, c, pipe = best
tf1 = f1_score(te.y, pipe.predict(te[col]))
vocab = pipe.named_steps["tfidf"].get_feature_names_out()
order = pipe.named_steps["clf"].coef_.ravel().argsort()
res = {"C": c, "val_f1": round(float(vf1), 5), "test_f1": round(float(tf1), 5),
       "top_real": [repr(vocab[i]) for i in order[:30]],
       "top_fake": [repr(vocab[i]) for i in order[::-1][:30]]}
print(f"test F1={tf1:.4f}")
print("REAL:", " ".join(res["top_real"]))
print("FAKE:", " ".join(res["top_fake"]))
with open(C.RESULTS / "probe_chars.json", "w", encoding="utf-8") as f:
    json.dump(res, f, ensure_ascii=False, indent=2)