"""
BERT-model til kodning 1: er overskriften politisk (1) eller ej (0)?

Finjusterer en dansk BERT-model på de manuelt kodede overskrifter i
bert/traeningsdata.csv (lavet af bert_data.R). Køres fra R-mappen med
Python-miljøet i ~/speciale_bert/venv:

    PY=~/speciale_bert/venv/bin/python

    # 1. Evaluér med krydsvalidering (træner K modeller, hver testet på den del, den ikke så)
    $PY bert_politisk.py evaluer

    # 2. Træn den endelige model på alle kodede overskrifter og gem den
    $PY bert_politisk.py traen

    # 3. Forudsig for nye overskrifter (CSV med kolonnerne article_id og title)
    $PY bert_politisk.py forudsig --ind fil.csv --ud resultat.csv

Resultater:
    bert/evaluering.txt        præcision, recall og F1 pr. fold og samlet
    bert/oof_forudsigelser.csv modellens bud på hver kodet overskrift fra
                               krydsvalideringen, til at finde fejl
    ~/speciale_bert/modeller/politisk   den gemte model (uden for OneDrive,
                               da den fylder over 1 GB)
"""

import argparse
import os
import random
import time

import numpy as np
import pandas as pd
import torch
from sklearn.metrics import confusion_matrix, precision_recall_fscore_support
from sklearn.model_selection import StratifiedKFold
from torch.utils.data import DataLoader
from transformers import (AutoModelForSequenceClassification, AutoTokenizer,
                          get_linear_schedule_with_warmup)

# ------------------------------------------------------------
# Indstillinger
# ------------------------------------------------------------
MODEL = "vesteinn/DanskBERT"   # dansk XLM-RoBERTa-model (base)
MAX_LAENGDE = 64               # tokens; overskrifter er sjældent over 30
EPOKER = 4
BATCH = 16
LAERINGSRATE = 2e-5
FOLDS = 5
SEED = 2027
GRAENSE = 0.5                  # sandsynlighed, hvor en overskrift kodes politisk

DATA = "bert/traeningsdata.csv"
MODELMAPPE = os.path.expanduser("~/speciale_bert/modeller/politisk")

ENHED = "mps" if torch.backends.mps.is_available() else "cpu"


def saet_seed(seed=SEED):
    random.seed(seed)
    np.random.seed(seed)
    torch.manual_seed(seed)


def laes_data():
    d = pd.read_csv(DATA)
    d = d[d["title"].notna() & d["politisk"].isin([0, 1])].reset_index(drop=True)
    return d


def batches(tekster, tokenizer, labels=None, batch=BATCH, bland=False):
    idx = list(range(len(tekster)))
    if bland:
        random.shuffle(idx)
    for s in range(0, len(idx), batch):
        i = idx[s:s + batch]
        enc = tokenizer([tekster[j] for j in i], padding=True, truncation=True,
                        max_length=MAX_LAENGDE, return_tensors="pt")
        enc = {k: v.to(ENHED) for k, v in enc.items()}
        if labels is not None:
            enc["labels"] = torch.tensor([labels[j] for j in i]).to(ENHED)
        yield enc


def traen_model(tekster, labels):
    saet_seed()
    tokenizer = AutoTokenizer.from_pretrained(MODEL)
    model = AutoModelForSequenceClassification.from_pretrained(MODEL, num_labels=2).to(ENHED)
    opt = torch.optim.AdamW(model.parameters(), lr=LAERINGSRATE, weight_decay=0.01)
    trin = EPOKER * ((len(tekster) + BATCH - 1) // BATCH)
    plan = get_linear_schedule_with_warmup(opt, int(0.1 * trin), trin)
    model.train()
    for epoke in range(EPOKER):
        tab = []
        for enc in batches(tekster, tokenizer, labels, bland=True):
            ud = model(**enc)
            ud.loss.backward()
            opt.step()
            plan.step()
            opt.zero_grad()
            tab.append(ud.loss.item())
        print(f"  epoke {epoke + 1}/{EPOKER}: tab {np.mean(tab):.3f}", flush=True)
    return model, tokenizer


@torch.no_grad()
def sandsynligheder(model, tokenizer, tekster, batch=128):
    model.eval()
    p = []
    for enc in batches(tekster, tokenizer, batch=batch):
        p.append(torch.softmax(model(**enc).logits, dim=-1)[:, 1].cpu().numpy())
    return np.concatenate(p) if p else np.array([])


def maal(y, pred):
    pr, re, f1, _ = precision_recall_fscore_support(y, pred, average="binary", zero_division=0)
    return pr, re, f1


def evaluer():
    d = laes_data()
    tekster, y = d["title"].tolist(), d["politisk"].to_numpy()
    print(f"{len(d)} kodede overskrifter, {y.sum()} politiske. Enhed: {ENHED}")
    folds = StratifiedKFold(n_splits=FOLDS, shuffle=True, random_state=SEED)
    p = np.zeros(len(d))
    linjer = []
    for k, (tr, te) in enumerate(folds.split(tekster, y), 1):
        print(f"Fold {k}/{FOLDS}")
        model, tok = traen_model([tekster[i] for i in tr], y[tr].tolist())
        p[te] = sandsynligheder(model, tok, [tekster[i] for i in te])
        pr, re, f1 = maal(y[te], p[te] >= GRAENSE)
        linjer.append(f"Fold {k}: præcision {pr:.2f}, recall {re:.2f}, F1 {f1:.2f} (n = {len(te)})")
        print("  " + linjer[-1])
        del model
        if ENHED == "mps":
            torch.mps.empty_cache()

    pred = (p >= GRAENSE).astype(int)
    pr, re, f1 = maal(y, pred)
    tn, fp, fn, tp = confusion_matrix(y, pred, labels=[0, 1]).ravel()
    rapport = "\n".join([
        f"BERT, kodning 1 (politisk). Model: {MODEL}",
        f"{FOLDS}-fold krydsvalidering på {len(d)} overskrifter ({y.sum()} politiske), "
        f"grænse {GRAENSE}, {EPOKER} epoker",
        "",
        *linjer,
        "",
        f"Samlet: præcision {pr:.2f}, recall {re:.2f}, F1 {f1:.2f}",
        f"Rigtigt politisk {tp}, forkert politisk {fp}, overset politisk {fn}, "
        f"rigtigt ikke-politisk {tn}",
        "",
        "Bemærk: træningsdata er beriget med politiske overskrifter, så tallene",
        "gælder ikke direkte for hele datasættet. Det kræver et separat testsæt.",
    ])
    os.makedirs("bert", exist_ok=True)
    with open("bert/evaluering.txt", "w", encoding="utf-8") as f:
        f.write(rapport + "\n")
    d["p_politisk"] = p.round(3)
    d["forudsagt"] = pred
    d["fejl"] = (pred != y).astype(int)
    d.sort_values(["fejl", "p_politisk"], ascending=False).to_csv(
        "bert/oof_forudsigelser.csv", index=False)
    print("\n" + rapport)


def traen():
    d = laes_data()
    print(f"Træner på {len(d)} overskrifter ({d['politisk'].sum()} politiske). Enhed: {ENHED}")
    model, tok = traen_model(d["title"].tolist(), d["politisk"].tolist())
    os.makedirs(MODELMAPPE, exist_ok=True)
    model.save_pretrained(MODELMAPPE)
    tok.save_pretrained(MODELMAPPE)
    print("Gemt i", MODELMAPPE)


def forudsig(ind, ud, batch=256):
    tok = AutoTokenizer.from_pretrained(MODELMAPPE)
    model = AutoModelForSequenceClassification.from_pretrained(MODELMAPPE).to(ENHED)
    foerste = True
    start, n = time.time(), 0
    for del_ in pd.read_csv(ind, usecols=["article_id", "title"], chunksize=50_000):
        del_ = del_[del_["title"].notna()]
        del_["p_politisk"] = sandsynligheder(model, tok, del_["title"].astype(str).tolist(),
                                             batch=batch).round(4)
        del_[["article_id", "p_politisk"]].to_csv(ud, mode="w" if foerste else "a",
                                                  header=foerste, index=False)
        foerste = False
        n += len(del_)
        print(f"  {n:,} overskrifter ({n / (time.time() - start):.0f} pr. sekund)", flush=True)


if __name__ == "__main__":
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("trin", choices=["evaluer", "traen", "forudsig"])
    ap.add_argument("--ind", help="CSV med article_id og title (til forudsig)")
    ap.add_argument("--ud", help="fil til resultatet (til forudsig)")
    ap.add_argument("--epoker", type=int, default=EPOKER, help="antal epoker (standard 4)")
    a = ap.parse_args()
    EPOKER = a.epoker
    if a.trin == "evaluer":
        evaluer()
    elif a.trin == "traen":
        traen()
    else:
        forudsig(a.ind, a.ud)
