"""Données RÉELLES : vraies villes du Maroc (GeoNames : coordonnées + population).
 - dépôt : Casablanca
 - petit : les 11 plus grandes autres villes
 - grand : les 99 plus grandes autres villes
Demande (tonnes) : 1 à 10, croissante avec le LOGARITHME de la population (hypothèse du projet).
Prérequis : pip install geonamescache pandas numpy"""
import json, math, numpy as np, pandas as pd, geonamescache

c = pd.DataFrame(geonamescache.GeonamesCache().get_cities().values())
ma = c[c.countrycode == "MA"].sort_values("population", ascending=False).reset_index(drop=True)
depot = ma[ma.name == "Casablanca"].iloc[0]
others = ma[ma.name != "Casablanca"]

def table(towns):
    pmin, pmax = ma.population.min(), others.population.max()
    dem = [int(round(1 + 9 * math.log(p / pmin) / math.log(pmax / pmin))) for p in towns.population]
    rows = [("DEP", "Casablanca (dépôt)", round(depot.latitude, 5), round(depot.longitude, 5), 0, int(depot.population))]
    for i, (t, d) in enumerate(zip(towns.itertuples(), dem), 1):
        rows.append((f"V{i:03d}", t.name, round(t.latitude, 5), round(t.longitude, 5), d, int(t.population)))
    return pd.DataFrame(rows, columns=["code", "ville", "lat", "lon", "demande", "population"])

small, large = table(others.head(11)), table(others.head(99))
small.to_csv("customers_small.csv", index=False); large.to_csv("customers_large.csv", index=False)
# flotte : capacité = demande moyenne par camion + 20 % de marge
params = {"small": {"K": 3, "Q": math.ceil(small.demande.sum() / 3 * 1.2)},
          "large": {"K": 0, "Q": math.ceil(large.demande.sum() / 10 * 1.2)}}
json.dump(params, open("params.json", "w"))
print("petit :", len(small) - 1, "villes, demande", small.demande.sum(), params["small"])
print("grand :", len(large) - 1, "villes, demande", large.demande.sum(), params["large"])
