"""Rebuild the ACTG 175 team analysis. See README.md for inputs and options."""
import argparse
import numpy as np
import pandas as pd
from sklearn.compose import ColumnTransformer
from sklearn.ensemble import RandomForestClassifier
from sklearn.impute import SimpleImputer
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import confusion_matrix, roc_auc_score, average_precision_score
from sklearn.model_selection import train_test_split, GridSearchCV
from sklearn.pipeline import Pipeline
from sklearn.preprocessing import OneHotEncoder, StandardScaler

def read_input(path=None):
    if path:
        return pd.read_csv(path)
    from ucimlrepo import fetch_ucirepo
    data = fetch_ucirepo(id=890).data
    return pd.concat([data.features, data.targets], axis=1)

# %% Features and split
BASE = "age wtkg hemo homo drugs karnof oprior z30 zprior preanti race gender str2 strat symptom cd40 cd80".split()
CATS = "hemo homo drugs oprior z30 zprior race gender str2 strat symptom treat_bin".split()

def split_data(frame):
    raw = frame[BASE + ["cid", "trt"]].apply(pd.to_numeric)
    if not raw.cid.isin([0, 1]).all() or not raw.trt.isin([0, 1, 2, 3]).all():
        raise ValueError("Check label and treatment coding")
    X = raw[BASE].copy()
    X["treat_bin"] = (raw.trt > 0).astype(int)
    for name in ["cd40", "karnof"]:
        X["treat_x_" + name] = X.treat_bin * X[name]
    for name in CATS[:-1]:
        X[name] = X[name].astype("category")
    y = raw.cid.astype(int)
    return train_test_split(X, y, test_size=0.20, random_state=42, stratify=y)

# %% Fold-specific preprocessing
def pipeline(X, classifier, scale=False):
    nums = [c for c in X if c not in CATS]
    steps = [("fill", SimpleImputer(strategy="median"))]
    if scale:
        steps.append(("scale", StandardScaler()))
    cats = Pipeline([
        ("fill", SimpleImputer(strategy="most_frequent")),
        ("encode", OneHotEncoder(handle_unknown="ignore", sparse_output=False))
    ])
    prep = ColumnTransformer([("numeric", Pipeline(steps), nums),
                              ("categorical", cats, CATS)])
    return Pipeline([("features", prep), ("model", classifier)])

# %% Candidate models
def candidates(y):
    yield ("Logistic regression",
           LogisticRegression(solver="liblinear", class_weight="balanced",
                              max_iter=5000, random_state=42),
           dict(C=[0.01, 0.1, 1, 10], penalty=["l1", "l2"]),
           dict(C=0.01, penalty="l2"))
    yield ("Random forest",
           RandomForestClassifier(class_weight="balanced", random_state=42, n_jobs=1),
           dict(n_estimators=[200, 500], max_depth=[3, 5, 10, None],
                min_samples_leaf=[1, 5, 10], max_features=["sqrt", "log2"]),
           dict(n_estimators=500, max_depth=5, min_samples_leaf=10, max_features="sqrt"))
    from xgboost import XGBClassifier
    yield ("XGBoost",
           XGBClassifier(objective="binary:logistic", eval_metric="logloss",
                         scale_pos_weight=float((y == 0).sum() / (y == 1).sum()),
                         random_state=42, n_jobs=1),
           dict(n_estimators=[100, 200, 300], max_depth=[2, 3, 4],
                learning_rate=[0.01, 0.05, 0.10], subsample=[0.8, 1.0],
                colsample_bytree=[0.8, 1.0], min_child_weight=[1, 3, 5]),
           dict(n_estimators=100, max_depth=2, learning_rate=0.05, subsample=1.0,
                colsample_bytree=0.8, min_child_weight=3))

# %% Training and evaluation
def evaluate(parts, specs, selected=False):
    X, test, y, truth = parts
    rows = []
    for name, estimator, grid, fixed in specs:
        model = pipeline(X, estimator, scale=(name == "Logistic regression"))
        if selected:
            model.set_params(**{"model__" + k: v for k, v in fixed.items()})
        else:
            params = {"model__" + k: v for k, v in grid.items()}
            model = GridSearchCV(model, params, cv=5, scoring="roc_auc",
                                 n_jobs=1, refit=True, error_score="raise")
        model.fit(X, y)
        prob = model.predict_proba(test)[:, 1]
        tn, fp, fn, tp = confusion_matrix(truth, model.predict(test), labels=[0, 1]).ravel()
        rows.append(dict(model=name, tn=tn, fp=fp, fn=fn, tp=tp,
                         roc_auc=roc_auc_score(truth, prob),
                         average_precision=average_precision_score(truth, prob)))
    return pd.DataFrame(rows)

def train(path=None, selected=False):
    parts = split_data(read_input(path))
    return evaluate(parts, candidates(parts[2]), selected)

# %% Command line
if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--csv")
    parser.add_argument("--selected", action="store_true")
    args = parser.parse_args()
    print(train(args.csv, args.selected).round(3).to_string(index=False))
