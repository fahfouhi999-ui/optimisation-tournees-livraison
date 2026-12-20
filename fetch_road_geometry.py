"""Télécharge la FORME réelle des routes (OSRM) pour chaque tournée de routes.csv.
À lancer APRÈS solve.py, avec internet : python fetch_road_geometry.py
Crée geometry.csv (une ligne par tournée). Relancez-le si besoin : il reprend où il s'est arrêté."""
import json, os, time, urllib.request, pandas as pd
URL = "https://router.project-osrm.org/route/v1/driving/{}?overview=simplified&geometries=geojson"
routes = pd.read_csv("routes.csv")
rows = pd.read_csv("geometry.csv").to_dict("records") if os.path.exists("geometry.csv") else []
have = {r["key"] for r in rows}; cache = {}; fails = 0
groups = list(routes.groupby(["jeu", "methode", "capacite", "camion"], sort=False))
for i, ((jeu, m, q, k), g) in enumerate(groups, 1):
    key = f"{jeu}|{m}|{q}|{k}"
    if key in have: continue
    g = g.sort_values("ordre"); coords = ";".join(f"{lo},{la}" for la, lo in zip(g.lat, g.lon))
    pts = cache.get(coords)                      # deux méthodes qui donnent la même tournée : un seul appel
    for attempt in range(3):
        if pts: break
        try:
            with urllib.request.urlopen(URL.format(coords), timeout=60) as r: data = json.load(r)
            if data.get("code") == "Ok":
                pts = ";".join(f"{x:.4f},{y:.4f}" for x, y in data["routes"][0]["geometry"]["coordinates"])
        except Exception: time.sleep(3)
    if not pts: fails += 1; print(f"[{i}/{len(groups)}] échec pour {key}"); continue
    cache[coords] = pts; rows.append({"key": key, "pts": pts}); have.add(key)
    print(f"[{i}/{len(groups)}] ok"); time.sleep(0.6)
    if i % 10 == 0: pd.DataFrame(rows).to_csv("geometry.csv", index=False)
pd.DataFrame(rows).to_csv("geometry.csv", index=False)
print("terminé :", len(rows), "tournées enregistrées,", fails, "échecs (relancez le script pour réessayer)")
