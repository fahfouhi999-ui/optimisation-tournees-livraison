"""Télécharge la FORME réelle des routes (OSRM) pour les tournées de routes.csv.
Par défaut, récupère :
 - toutes les tournées du scénario par défaut (petit & grand, toutes méthodes)
 - plus toutes les autres capacités du petit jeu.
Avec --all, récupère aussi tous les scénarios secondaires du grand jeu.
Gère les tournées de > 80 arrêts en découpant automatiquement en segments.
Relancez le script si besoin : il reprend où il s'est arrêté."""
import json
import os
import sys
import time
import urllib.request
import pandas as pd

URL = "https://router.project-osrm.org/route/v1/driving/{}?overview=simplified&geometries=geojson"
MAX_WP = 80


def fetch_segment(coords_list, retries=3):
    url = URL.format(";".join(coords_list))
    for attempt in range(1, retries + 1):
        try:
            with urllib.request.urlopen(url, timeout=60) as r:
                data = json.load(r)
            if data.get("code") == "Ok":
                return data["routes"][0]["geometry"]["coordinates"]
        except Exception:
            time.sleep(1.5 * attempt)
    return None


def fetch_route_pts(coords_list):
    if len(coords_list) <= MAX_WP:
        xy = fetch_segment(coords_list)
        if xy is None:
            return None
    else:
        xy = []
        i = 0
        while i < len(coords_list) - 1:
            chunk = coords_list[i:i + MAX_WP]
            part = fetch_segment(chunk)
            if part is None:
                return None
            if xy and part:
                xy.extend(part[1:])
            else:
                xy.extend(part)
            i += MAX_WP - 1
    # Simplifie légèrement si très dense pour garder geometry.csv rapide dans Shiny
    if len(xy) > 220:
        step = max(1, len(xy) // 180)
        xy = xy[::step] + ([xy[-1]] if xy[-1] != xy[::step][-1] else [])
    return ";".join(f"{x:.4f},{y:.4f}" for x, y in xy)


if __name__ == "__main__":
    fetch_all = "--all" in sys.argv
    with open("params.json", encoding="utf-8") as f:
        P = json.load(f)
    routes = pd.read_csv("routes.csv", encoding="utf-8")
    rows = pd.read_csv("geometry.csv", encoding="utf-8").to_dict("records") if os.path.exists("geometry.csv") else []
    have = {r["key"] for r in rows}
    cache = {}
    fails = 0

    def_caps = {"petit": P["small"]["Q"], "grand": P["large"]["Q"]}
    groups = list(routes.groupby(["jeu", "methode", "capacite", "camion"], sort=False))
    if not fetch_all:
        # Toujours tout le scénario par défaut + petit jeu complet
        groups = [
            (k, g) for k, g in groups
            if k[0] == "petit" or k[2] == def_caps[k[0]]
        ]

    # Retire d'abord les clés obsolètes qui ne sont plus dans routes.csv
    valid_keys = {f"{jeu}|{m}|{q}|{k}" for (jeu, m, q, k), _ in routes.groupby(["jeu", "methode", "capacite", "camion"], sort=False)}
    rows = [r for r in rows if r["key"] in valid_keys]
    have = {r["key"] for r in rows}

    todo = [(k, g) for k, g in groups if f"{k[0]}|{k[1]}|{k[2]}|{k[3]}" not in have]
    print(f"{len(todo)} tournées à télécharger ({len(rows)} déjà en cache)...")

    for i, ((jeu, m, q, k), g) in enumerate(todo, 1):
        key = f"{jeu}|{m}|{q}|{k}"
        g = g.sort_values("ordre")
        coords_list = [f"{lo:.5f},{la:.5f}" for la, lo in zip(g.lat, g.lon)]
        ck = ";".join(coords_list)
        pts = cache.get(ck)
        if not pts:
            pts = fetch_route_pts(coords_list)
            if pts:
                cache[ck] = pts
                time.sleep(0.25)
        if not pts:
            fails += 1
            print(f"[{i}/{len(todo)}] échec pour {key}")
            continue
        rows.append({"key": key, "pts": pts})
        have.add(key)
        if i % 15 == 0 or i == len(todo):
            print(f"[{i}/{len(todo)}] ok")
            pd.DataFrame(rows).to_csv("geometry.csv", index=False, encoding="utf-8")

    pd.DataFrame(rows).to_csv("geometry.csv", index=False, encoding="utf-8")
    print(f"Terminé : {len(rows)} tournées enregistrées dans geometry.csv, {fails} échecs.")
