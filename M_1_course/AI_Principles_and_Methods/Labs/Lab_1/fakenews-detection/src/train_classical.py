"""Рівень 1 — classical ML: TF-IDF + Logistic Regression / Linear SVM

Запуск:  python -m src.train_classical --variant clean
         python -m src.train_classical --variant raw --no-cv

Протокол:
  * TF-IDF навчається (fit) лише на train
  * C підбирається на validation, test використовується один раз
  * SStratified 5-fold CV на train з обраним C
"""
import argparse
import time

import joblib
import numpy as np
from sklearn.feature_extraction.text import TfidfVectorizer
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import f1_score
from sklearn.model_selection import StratifiedKFold, cross_val_score
from sklearn.pipeline import Pipeline
from sklearn.svm import LinearSVC

from . import config as C
from .common import (ResourceTracker, classification_metrics, device_info, load_split,
                     path_size_mb, save_predictions, save_run, set_seed, subsample)

P = C.CLASSICAL


def make_pipeline(model: str, c: float) -> Pipeline:
    vec = TfidfVectorizer(lowercase=True, max_features=P["max_features"],
                          ngram_range=tuple(P["ngram_range"]), min_df=P["min_df"],
                          max_df=P["max_df"], sublinear_tf=P["sublinear_tf"],
                          dtype=np.float32)
    if model == "logreg":
        clf = LogisticRegression(C=c, max_iter=2000, solver="liblinear", random_state=C.SEED)
    elif model == "linsvc":
        clf = LinearSVC(C=c, random_state=C.SEED)
    else:
        raise ValueError(model)
    return Pipeline([("tfidf", vec), ("clf", clf)])


def scores(pipe, texts):
    clf = pipe.named_steps["clf"]
    if hasattr(clf, "predict_proba"):
        return pipe.predict_proba(texts)[:, 1]
    return pipe.decision_function(texts)


def top_features(pipe, k=25):
    """Найвагоміші n-грами: показує, на що спирається модель"""
    vocab = np.array(pipe.named_steps["tfidf"].get_feature_names_out())
    coef = pipe.named_steps["clf"].coef_.ravel()
    order = np.argsort(coef)
    return {"fake": [(vocab[i], round(float(coef[i]), 3)) for i in order[::-1][:k]],
            "real": [(vocab[i], round(float(coef[i]), 3)) for i in order[:k]]}


def run(model: str, variant: str, do_cv: bool, n_train: int | None):
    set_seed(C.SEED)
    data = load_split(variant)
    Xtr, ytr, _ = subsample(*data["train"], n_train, C.SEED)
    Xva, yva, _ = data["val"]
    Xte, yte, ids_te = data["test"]

    # підбір C на validation
    t0 = time.perf_counter()
    val_f1 = {}
    for c in P["C_grid"]:
        pipe = make_pipeline(model, c).fit(Xtr, ytr)
        val_f1[c] = round(float(f1_score(yva, pipe.predict(Xva))), 5)
        print(f"  {model} C={c}: val F1={val_f1[c]:.4f}")
    best_c = max(val_f1, key=val_f1.get)
    tuning_s = round(time.perf_counter() - t0, 2)

    # фінальне навчання з обраним C (заміряємо час і пам'ять)
    with ResourceTracker() as rt_train:
        pipe = make_pipeline(model, best_c).fit(Xtr, ytr)

    # inference на test
    with ResourceTracker() as rt_inf:
        y_pred = pipe.predict(Xte)
    y_score = scores(pipe, Xte)

    # CV на train для стабільності
    cv = None
    if do_cv:
        skf = StratifiedKFold(n_splits=P["cv_folds"], shuffle=True, random_state=C.SEED)
        f1s = cross_val_score(make_pipeline(model, best_c), Xtr, ytr, cv=skf,
                              scoring="f1", n_jobs=1)
        cv = {"folds": P["cv_folds"], "f1": [round(float(x), 5) for x in f1s],
              "f1_mean": round(float(f1s.mean()), 5), "f1_std": round(float(f1s.std()), 5)}

    # розмір і складність
    C.MODELS.mkdir(parents=True, exist_ok=True)
    path = C.MODELS / f"{model}__{variant}.joblib"
    joblib.dump(pipe, path)
    clf = pipe.named_steps["clf"]
    n_params = int(clf.coef_.size + np.size(clf.intercept_))

    res = {
        "model": model, "level": "classical", "variant": variant, "seed": C.SEED,
        "hyperparams": {**{k: v for k, v in P.items() if k != "C_grid"}, "C": best_c},
        "val_f1_by_C": {str(k): v for k, v in val_f1.items()},
        "test": classification_metrics(yte, y_pred, y_score),
        "cv": cv,
        "n_train": len(ytr),
        "resources": {
            "tuning_seconds": tuning_s,
            "train": rt_train.result,
            "inference": {**rt_inf.result,
                          "ms_per_sample": round(1000 * rt_inf.result["seconds"] / len(yte), 4)},
        },
        "complexity": {"n_params": n_params,
                       "n_features": len(pipe.named_steps["tfidf"].vocabulary_),
                       "model_size_mb": path_size_mb(path), "needs_gpu": False},
        "device": device_info(),
    }
    if model == "logreg":
        res["top_features"] = top_features(pipe)
    save_run(res)
    save_predictions(model, variant, C.SEED, ids_te, yte, y_pred, y_score)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--variant", choices=C.VARIANTS, default="clean")
    ap.add_argument("--models", nargs="+", default=["logreg", "linsvc"])
    ap.add_argument("--no-cv", action="store_true", help="пропустити 5-fold CV")
    ap.add_argument("--n-train", type=int, default=None, help="підвибірка train")
    a = ap.parse_args()
    for m in a.models:
        run(m, a.variant, not a.no_cv, a.n_train)


if __name__ == "__main__":
    main()
