"""Télécharge les VRAIES distances routières (km) entre toutes les villes avec le service
public OSRM (OpenStreetMap). À lancer chez vous, avec internet : python fetch_road_distances.py
Crée dist_small.csv et dist_large.csv. Sans ces fichiers, solve.py utilise une approximation."""
import json, sys, urllib.request, numpy as np, pandas as pd
URL = "https://router.project-osrm.org/table/v1/driving/{}?annotations=distance"
for jeu in ("small", "large"):
    df = pd.read_csv(f"customers_{jeu}.csv")
    coords = ";".join(f"{lon},{lat}" for lat, lon in zip(df.lat, df.lon))
    try:
        with urllib.request.urlopen(URL.format(coords), timeout=120) as r: data = json.load(r)
    except Exception as e:
        sys.exit(f"Échec du téléchargement ({e}). Vérifiez internet, ou réessayez plus tard.")
    if data.get("code") != "Ok": sys.exit(f"Réponse OSRM : {data.get('code')} {data.get('message', '')}")
    D = np.array(data["distances"], dtype=float) / 1000
    if np.isnan(D).any(): sys.exit("Certaines villes n'ont pas de route entre elles (valeurs manquantes).")
    pd.DataFrame(D).to_csv(f"dist_{jeu}.csv", index=False, header=False)
    print(jeu, ":", D.shape, "distances routières enregistrées, max", round(D.max()), "km")
