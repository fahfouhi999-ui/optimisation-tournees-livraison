"""Télécharge les VRAIES distances routières (km) entre toutes les villes avec le service
public OSRM (OpenStreetMap), par blocs pour contourner la limite de 100 points par requête.
À lancer avec internet : python fetch_road_distances.py
Crée dist_small.csv et dist_large.csv."""
import json
import sys
import time
import urllib.request
import numpy as np
import pandas as pd

BASE_URL = "https://router.project-osrm.org/table/v1/driving/{}?annotations=distance&sources={}&destinations={}"
SINGLE_URL = "https://router.project-osrm.org/table/v1/driving/{}?annotations=distance"
BLOCK = 45  # max 90 coordonnées par requête (< limite publique OSRM de 100)


def fetch_json(url, retries=4):
    last_err = None
    for attempt in range(1, retries + 1):
        try:
            with urllib.request.urlopen(url, timeout=90) as r:
                data = json.load(r)
            if data.get("code") == "Ok":
                return data
            last_err = f"{data.get('code')} {data.get('message', '')}"
        except Exception as e:
            last_err = str(e)
        time.sleep(1.5 * attempt)
    raise RuntimeError(f"Échec OSRM après {retries} tentatives : {last_err}")


def fetch_matrix(df, label):
    n = len(df)
    coords = [f"{lon:.5f},{lat:.5f}" for lat, lon in zip(df.lat, df.lon)]

    if n <= 95:
        data = fetch_json(SINGLE_URL.format(";".join(coords)))
        D = np.array(data["distances"], dtype=float) / 1000.0
        print(f"{label} : {D.shape} téléchargé en 1 requête.")
        return D

    D = np.full((n, n), np.nan, dtype=float)
    blocks = [list(range(i, min(i + BLOCK, n))) for i in range(0, n, BLOCK)]
    pairs = [(a, b) for a in range(len(blocks)) for b in range(a, len(blocks))]
    print(f"{label} : {n} villes -> {len(pairs)} blocs (taille {BLOCK})...")

    for idx, (a, b) in enumerate(pairs, 1):
        ia, ib = blocks[a], blocks[b]
        if a == b:
            c_str = ";".join(coords[i] for i in ia)
            src = ";".join(str(k) for k in range(len(ia)))
            dst = src
        else:
            c_list = [coords[i] for i in ia] + [coords[j] for j in ib]
            c_str = ";".join(c_list)
            src = ";".join(str(k) for k in range(len(ia)))
            dst = ";".join(str(len(ia) + k) for k in range(len(ib)))

        data = fetch_json(BASE_URL.format(c_str, src, dst))
        mat = np.array(data["distances"], dtype=float) / 1000.0
        for ri, gi in enumerate(ia):
            for ci, gj in enumerate(ib):
                D[gi, gj] = mat[ri, ci]
                if a != b:
                    D[gj, gi] = mat[ri, ci]
        if idx % 5 == 0 or idx == len(pairs):
            print(f"  [{idx}/{len(pairs)}] blocs ok")
        time.sleep(0.35)
    return D


def clean_disconnected(df, D, label):
    """Retire d'éventuelles localités sans route vers le dépôt (NaN)."""
    bad = np.where(np.isnan(D[0, :]) | np.isnan(D[:, 0]))[0]
    # Vérifie aussi toute ligne avec des NaN
    bad = sorted(set(bad.tolist()) | set(np.where(np.isnan(D).any(axis=1))[0].tolist()))
    bad = [i for i in bad if i != 0]
    if bad:
        names = [df.iloc[i].ville for i in bad]
        print(f"  ATTENTION {label} : {len(bad)} localité(s) sans route OSRM retirée(s) : {', '.join(names[:10])}")
        keep = [i for i in range(len(df)) if i not in bad]
        df = df.iloc[keep].reset_index(drop=True)
        # Recalcule des codes V001..VNNN propres
        df["code"] = ["DEP"] + [f"V{i:03d}" for i in range(1, len(df))]
        D = D[np.ix_(keep, keep)]
    return df, D


if __name__ == "__main__":
    for jeu in ("small", "large"):
        path = f"customers_{jeu}.csv"
        df = pd.read_csv(path, encoding="utf-8")
        try:
            D = fetch_matrix(df, jeu)
        except Exception as e:
            sys.exit(f"Échec du téléchargement pour {jeu} ({e}).")
        df, D = clean_disconnected(df, D, jeu)
        if np.isnan(D).any():
            sys.exit(f"Valeurs manquantes restantes dans {jeu} après nettoyage.")
        # Symétrise légèrement pour la cohérence CVRP
        D = (D + D.T) / 2.0
        np.fill_diagonal(D, 0.0)
        df.to_csv(path, index=False, encoding="utf-8")
        pd.DataFrame(np.round(D, 3)).to_csv(f"dist_{jeu}.csv", index=False, header=False)
        print(f"{jeu} : {D.shape}, max = {round(D.max())} km, enregistré.")
