"""Données RÉELLES : vraies villes du Maroc (GeoNames : coordonnées + population).
 - Dépôt : Casablanca (DEP)
 - Petit jeu : les 11 plus grandes autres villes (pour la méthode exacte)
 - Grand jeu : toutes les villes peuplées du Maroc disponibles dans GeoNames (MA.zip, ~400 villes),
   avec repli automatique sur geonamescache (~180 villes) si pas d'internet.
Demande (tonnes) : 1 à 10, croissante avec le LOGARITHME de la population (hypothèse du projet).
Prérequis : pip install geonamescache pandas numpy"""
import io
import json
import math
import urllib.request
import zipfile
import numpy as np
import pandas as pd


def load_geonames_ma_zip():
    """Télécharge MA.zip depuis GeoNames (~400 villes marocaines avec population > 0)."""
    url = "https://download.geonames.org/export/dump/MA.zip"
    raw = urllib.request.urlopen(url, timeout=30).read()
    zf = zipfile.ZipFile(io.BytesIO(raw))
    rows = []
    for line in zf.read("MA.txt").decode("utf-8").splitlines():
        parts = line.split("\t")
        if len(parts) < 15:
            continue
        fclass, fcode = parts[6], parts[7]
        pop = int(parts[14] or 0)
        if fclass != "P" or pop <= 0:
            continue
        rows.append({
            "name": parts[1].strip(),
            "lat": float(parts[4]),
            "lon": float(parts[5]),
            "population": pop,
            "fcode": fcode,
        })
    df = pd.DataFrame(rows)
    return df, "GeoNames MA.zip"


def load_geonamescache_ma():
    """Repli hors-ligne : geonamescache (~180 villes marocaines)."""
    import geonamescache
    c = pd.DataFrame(geonamescache.GeonamesCache().get_cities().values())
    ma = c[c.countrycode == "MA"][["name", "latitude", "longitude", "population"]].copy()
    ma = ma.rename(columns={"latitude": "lat", "longitude": "lon"})
    return ma, "geonamescache (repli hors-ligne)"


def clean_towns(df):
    """Déduplique les villes trop proches (< 2 km) ou de même nom en gardant la plus peuplée."""
    df = df[df.population > 0].sort_values("population", ascending=False).reset_index(drop=True)
    # Déduplication par nom normalisé (minuscule)
    df["norm"] = df["name"].str.strip().str.lower()
    df = df.drop_duplicates(subset=["norm"], keep="first").drop(columns=["norm"])
    # Déduplication géographique (garde la plus peuplée si deux entrées < 1.5 km)
    kept = []
    for row in df.itertuples(index=False):
        too_close = False
        for k in kept:
            if abs(row.lat - k.lat) < 0.015 and abs(row.lon - k.lon) < 0.015:
                too_close = True
                break
        if not too_close:
            kept.append(row)
    return pd.DataFrame(kept).reset_index(drop=True)


def build_table(depot, towns, pmin, pmax):
    """Construit le tableau CSV avec demande logarithmique entre 1 et 10 tonnes."""
    log_span = math.log(pmax / pmin)
    dem = [
        max(1, min(10, int(round(1 + 9 * math.log(max(p, pmin) / pmin) / log_span))))
        for p in towns.population
    ]
    rows = [("DEP", "Casablanca (dépôt)", round(depot.lat, 5), round(depot.lon, 5), 0, int(depot.population))]
    for i, (t, d) in enumerate(zip(towns.itertuples(index=False), dem), 1):
        rows.append((f"V{i:03d}", t.name, round(t.lat, 5), round(t.lon, 5), d, int(t.population)))
    return pd.DataFrame(rows, columns=["code", "ville", "lat", "lon", "demande", "population"])


if __name__ == "__main__":
    try:
        ma_raw, src = load_geonames_ma_zip()
    except Exception as e:
        print(f"Téléchargement GeoNames MA.zip impossible ({e}) -> repli sur geonamescache.")
        ma_raw, src = load_geonamescache_ma()

    ma = clean_towns(ma_raw)
    depot_rows = ma[ma.name.str.lower() == "casablanca"]
    if depot_rows.empty:
        raise SystemExit("Casablanca introuvable dans les données GeoNames.")
    depot = depot_rows.iloc[0]
    others = ma[ma.name.str.lower() != "casablanca"].reset_index(drop=True)

    pmin = int(others.population.min())
    pmax = int(others.population.max())

    small = build_table(depot, others.head(11), pmin, pmax)
    large = build_table(depot, others, pmin, pmax)

    small.to_csv("customers_small.csv", index=False, encoding="utf-8")
    large.to_csv("customers_large.csv", index=False, encoding="utf-8")

    tot_s = int(small.demande.sum())
    tot_l = int(large.demande.sum())

    # Scénarios de capacité réalistes (de camions serrés à gros porteurs)
    q_s_def = math.ceil(tot_s / 3 * 1.2)
    q_l_def = 130
    params = {
        "source": src,
        "small": {
            "K": 3,
            "Q": q_s_def,
            "scenarios": sorted({30, 35, q_s_def, 55, 65}),
        },
        "large": {
            "K": 0,
            "Q": q_l_def,
            "scenarios": [80, 100, 130, 160, 200],
        },
    }
    with open("params.json", "w", encoding="utf-8") as f:
        json.dump(params, f, indent=2, ensure_ascii=False)

    print(f"Source : {src}")
    print(f"Petit  : {len(small) - 1} villes, demande totale = {tot_s} t, défaut Q = {q_s_def} t, scénarios = {params['small']['scenarios']}")
    print(f"Grand  : {len(large) - 1} villes, demande totale = {tot_l} t, défaut Q = {q_l_def} t, scénarios = {params['large']['scenarios']}")
