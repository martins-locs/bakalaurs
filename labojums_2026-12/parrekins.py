"""Kļūdu matricas pārrēķins (2026. gada decembris).

Galīgā manual.xlsx versija (4431 atzīmes) repozitorijā nav pieejama, tāpēc labotie
rezultāti ir atvasināti no diviem avotiem:

1. sākotnējā rezultati/TP_FP_FN_rezultati.csv (git versija f8132fa), kurā ir galīgās
   manuālās versijas TP atzīmes BirdNet detekcijām un visas nesakritušās manuālās
   atzīmes (FN);
2. neapstrādātajiem BirdNet rezultātiem Q1 kvadrantam (proto/q1_*.csv, DataverseLV).

Noteikumi ir tie paši, kas izlabotajā 5_kludu_matrica.R:
- klausītie ieraksti = Q1 izlozētie ieraksti, izņemot Q1_M4 ierakstus no 2025-05-24;
- BirdNet detekcijas (latvia == 1) tiek atlasītas pēc audio_file + site_id;
- detekcija ir TP, ja tā vismaz 0,5 s pārklājas ar tās pašas sugas manuālu atzīmi;
- manuālās atzīmes ar kļūdaini ievadītu site_id tiek piesaistītas klausītajam ierakstam
  ar to pašu faila nosaukumu.

Lietošana:
    python parrekins.py --vecie VECAIS_TP_FP_FN_rezultati.csv \
        --atlase rezultati/ierakstu_atlase.csv --izvade rezultati proto/q1_*.csv
"""
import argparse
import os

import numpy as np
import pandas as pd

OV = [0, 0.5, 1, 1.5]
PAIR = ["audio_file", "site_id"]
KEY = PAIR + ["start", "end", "scientific_name", "overlap"]


def rnum(v):
    """Skaitlis tādā pierakstā, kādā to raksta R write_csv."""
    if pd.isna(v):
        return "NA"
    v = float(v)
    return str(int(v)) if v.is_integer() else repr(v)


def write_r(df, path, floatcols):
    d = df.copy()
    for c in floatcols:
        d[c] = d[c].map(rnum)
    d.to_csv(path, index=False, na_rep="NA")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--vecie", required=True, help="sākotnējais TP_FP_FN_rezultati.csv")
    ap.add_argument("--atlase", required=True, help="rezultati/ierakstu_atlase.csv")
    ap.add_argument("--izvade", required=True, help="mape labotajiem failiem")
    ap.add_argument("birdnet", nargs="+", help="BirdNet rezultātu CSV faili Q1 kvadrantam")
    a = ap.parse_args()
    os.makedirs(a.izvade, exist_ok=True)

    # 1. Klausīto ierakstu saraksts
    sel = pd.read_csv(a.atlase)
    q1 = sel[sel.quadrant == "Q1"].drop_duplicates(PAIR)
    klaus = q1[~((q1.sitename == "ML_Q1_M4") & (q1.audio_file >= "20250524"))]
    klaus = klaus[PAIR + ["sitename", "mic_type", "month"]]
    L = klaus[PAIR]
    print("Q1 izlozētie ieraksti:", len(q1), "| klausītie:", len(L))
    klaus.to_csv(os.path.join(a.izvade, "klausitie_ieraksti.csv"), index=False)

    # 2. BirdNet detekcijas klausītajos ierakstos
    keep = set(map(tuple, L.values))
    parts = []
    for path in a.birdnet:
        for ch in pd.read_csv(path, chunksize=500_000, low_memory=False):
            ch = ch[ch.latvia == 1]
            parts.append(ch[[k in keep for k in zip(ch.audio_file, ch.site_id)]])
    raw = pd.concat(parts, ignore_index=True)
    raw["scientific_name"] = raw.scientific_name.str.lower().str.strip()
    assert not raw.duplicated(KEY).any()
    print("BirdNet detekcijas klausītajos ierakstos:", raw.groupby("overlap").size().to_dict())

    # 3. Sākotnējie rezultāti: TP atzīmes un FN rindas (overlap no rindu secības)
    old = pd.read_csv(a.vecie, low_memory=False)
    old["scientific_name"] = old.scientific_name.str.lower().str.strip()
    cols = list(old.columns)
    old["ov_fill"] = old.overlap.ffill()
    old_b = old[old.confidence.notna()]
    fn = old[old.confidence.isna()].copy()
    fn["overlap"] = fn.ov_fill
    q1pairs = q1[PAIR]

    # Manuālās atzīmes ar site_id, kas nav Q1 izlasē
    ev = old[(old.TP == 1) | (old.FN == 1)][PAIR].drop_duplicates()
    mis = ev.merge(q1pairs.assign(ok=1), how="left", on=PAIR)
    mis = mis[mis.ok.isna()][PAIR]
    fn_mis = fn.merge(mis, on=PAIR)
    # pie pārklāšanās 0 nevienai no šīm atzīmēm nav TP, tāpēc FN rindas ir pilns saraksts
    assert old_b[(old_b.TP == 1) & (old_b.overlap == 0)].merge(mis, on=PAIR).empty
    ev_fix = fn_mis[fn_mis.overlap == 0][PAIR + ["start", "end", "scientific_name"]]
    one = L.groupby("audio_file").site_id.agg(["size", "first"])
    one = one[one["size"] == 1]["first"].rename("site_ok")
    ev_fix = ev_fix.join(one, on="audio_file").reset_index(drop=True)
    assert ev_fix.site_ok.notna().all()
    ev_fix["eid"] = ev_fix.index
    print("manuālās atzīmes ar izlabotu site_id:", len(ev_fix))

    # 4. TP atzīmes neapstrādātajām detekcijām
    old_tp = old_b[old_b.TP == 1].merge(L, on=PAIR)[KEY].assign(TP_old=1)
    lab = raw.merge(old_tp, on=KEY, how="left")
    lab["TP_old"] = lab.TP_old.fillna(0).astype(int)
    lab["did"] = np.arange(len(lab))
    cand = lab.merge(
        ev_fix.rename(columns={"site_ok": "site_id", "site_id": "site_typed", "start": "ms", "end": "me"})[
            PAIR + ["scientific_name", "ms", "me", "eid"]
        ],
        on=PAIR + ["scientific_name"],
    )
    cand = cand[(np.minimum(cand.end, cand.me) - np.maximum(cand.start, cand.ms)) >= 0.5]
    lab["TP"] = ((lab.TP_old == 1) | lab.did.isin(set(cand.did))).astype(int)
    lab["FP"] = 1 - lab.TP
    lab["FN"] = 0
    lab["response"] = lab.TP
    matched = {ov: set(cand[cand.overlap == ov].eid) for ov in OV}

    # 5. Rezultāti pa sugām un pārklāšanās vērtībām
    mis_keys = set(map(tuple, mis.values))
    sp_manual = set(old[(old.TP == 1) | (old.FN == 1)].scientific_name)
    met, full = [], []
    for ov in OV:
        b = lab[lab.overlap == ov]
        f = fn[fn.overlap == ov]
        f = f[[k not in mis_keys for k in zip(f.audio_file, f.site_id)]][cols].copy()
        f["overlap"] = np.nan
        add = ev_fix[~ev_fix.eid.isin(matched[ov])][["start", "end", "scientific_name", "audio_file", "site_ok"]]
        add = add.rename(columns={"site_ok": "site_id"}).reindex(columns=cols)
        add[["TP", "FP", "FN", "response"]] = [0, 0, 1, 0]
        full += [b[cols], f, add]
        g = b.groupby("scientific_name").TP.agg(TP="sum", n="size")
        fnc = pd.concat([f, add]).groupby("scientific_name").size()
        sp = sorted(set(g.index) | set(fnc.index) | sp_manual)
        t = pd.DataFrame({"overlap_analyzed": ov, "scientific_name": sp})
        t["TP"] = g.TP.reindex(sp).fillna(0).astype(int).values
        t["FP"] = (g.n - g.TP).reindex(sp).fillna(0).astype(int).values
        t["FN"] = fnc.reindex(sp).fillna(0).astype(int).values
        met.append(t)
    m = pd.concat(met, ignore_index=True)
    with np.errstate(divide="ignore", invalid="ignore"):
        m["precision"] = m.TP / (m.TP + m.FP)
        m["sensitivity"] = m.TP / (m.TP + m.FN)
        m["f1_score"] = 2 * m.precision * m.sensitivity / (m.precision + m.sensitivity)
        m["accuracy"] = m.TP / (m.TP + m.FP + m.FN)
        m["total_detections"] = m.TP + m.FP
        m["total_manual"] = m.TP + m.FN
        m["false_positive_rate"] = m.FP / (m.TP + m.FP)
        m["false_negative_rate"] = m.FN / (m.TP + m.FN)
    m = m.replace([np.inf, -np.inf], np.nan)
    ratio = ["precision", "sensitivity", "f1_score", "accuracy", "false_positive_rate", "false_negative_rate"]
    write_r(m, os.path.join(a.izvade, "metrika_pa_sugam.csv"), ["overlap_analyzed"] + ratio)

    rows = []
    for ov in OV:
        x = m[m.overlap_analyzed == ov]
        tp, fp, fnn = int(x.TP.sum()), int(x.FP.sum()), int(x.FN.sum())
        p, s = tp / (tp + fp), tp / (tp + fnn)
        rows.append(dict(overlap=ov, TP=tp, FP=fp, FN=fnn, precision=p, sensitivity=s, f1_score=2 * p * s / (p + s)))
    summ = pd.DataFrame(rows)
    write_r(summ, os.path.join(a.izvade, "TP_FP_FN_salidzinajums.csv"), ["overlap", "precision", "sensitivity", "f1_score"])
    print(summ.round(4).to_string(index=False))

    full = pd.concat(full, ignore_index=True)
    for c in ["site_id", "recording_id", "latvia", "week", "TP", "FP", "FN", "response"]:
        full[c] = full[c].astype("Int64")
    write_r(full, os.path.join(a.izvade, "TP_FP_FN_rezultati.csv"), ["start", "end", "overlap"])


if __name__ == "__main__":
    main()
