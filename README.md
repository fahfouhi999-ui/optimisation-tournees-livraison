# Optimisation des tournées de livraison au Maroc (CVRP)

Projet académique réalisé dans le cadre du module **Méthodes de Résolution des Systèmes Complexes** — **ESTD Dakhla** (Filière *Sciences des Données et Systèmes Intelligents*, Année universitaire 2026/2027).

- **Encadrante :** Pr. Asmae Yassine
- **Réalisé par :** Hassane Boufassi, Mohamed El Fahfouhi, Mohamed Boutajine
- **Dépôt GitHub :** https://github.com/fahfouhi999-ui/optimisation-tournees-livraison
- **Application en ligne (Cloud shinyapps.io) :** https://optimisation-tournees-livraison.shinyapps.io/cvrp-maroc/

---

## Présentation du projet

Ce projet modélise et résout le problème de tournées de véhicules avec contraintes de capacité (**CVRP — *Capacitated Vehicle Routing Problem***) appliqué à un réseau réel de villes marocaines desservies depuis un dépôt central à **Casablanca**.

L'objectif est de **minimiser la distance routière totale parcourue** tout en respectant la capacité maximale $Q$ (en tonnes) de chaque camion et en servant chaque ville exactement une fois.

### Algorithmes comparés (`solve.py`)
1. **Méthode exacte (Programmation Dynamique)** *(petit jeu uniquement)* :
   - **Held-Karp** sur chaque sous-ensemble faisable de clients ($\text{charge} \le Q$).
   - **Partitionnement optimal** par programmation dynamique en au plus $K + 1$ camions.
2. **Plus Proche Voisin (PPV)** : heuristique gloutonne constructive.
3. **PPV + 2-opt** : amélioration locale intra-tournée incrémentale par inversions 2-opt.
4. **Validation formelle (`verify_solution`)** : contrôle systématique de toutes les contraintes CVRP avant export.

---

## Données & Résultats principaux

- **Villes & populations :** GeoNames (`MA.zip`, repli hors ligne via `geonamescache`).
- **Distances & tracés routiers :** API publique **OSRM (OpenStreetMap)** (repli hors ligne : Haversine $\times 1{,}25$).
- **Modèle de demande :** 1 à 10 tonnes par ville, croissante avec $\ln(\text{population})$.

| Jeu de données | Clients | Capacité par défaut ($Q$) | Méthode | Camions | Distance totale | Temps |
|---|---|---|---|---:|---:|---:|
| **Petit** (`customers_small.csv`) | 11 | 42 t *(scénarios : 30–65 t)* | Exacte (DP) | 3 | **3 279,6 km** | 0,1813 s |
| **Petit** | 11 | 42 t | Plus proche voisin | 3 | 3 911,4 km | 0,0001 s |
| **Petit** | 11 | 42 t | PPV + 2-opt | 3 | 3 906,3 km | 0,0001 s |
| **Grand** (`customers_large.csv`) | 392 | 130 t *(scénarios : 80–200 t)* | Exacte (DP) | — | *Inapplicable ($2^{392}$ états)* | — |
| **Grand** | 392 | 130 t | Plus proche voisin | 18 | 35 200,6 km | 0,0572 s |
| **Grand** | 392 | 130 t | **PPV + 2-opt** | 18 | **33 542,8 km** *(−4,7 %)* | 0,0691 s |

---

## Application interactive R Shiny (`app.R`)

Interface moderne basée sur **`bslib`** (Bootstrap 5, mode clair/sombre, 6 fonds de carte), **`leaflet`**, **`plotly`** et **`DT`**, organisée en **7 onglets** :
1. **Carte** : KPIs, tracés routiers réels OSRM, filtres par jeu, capacité $Q$, méthode et camions.
2. **Tournées** : graphiques charge/capacité libre, distance par camion et tableau détaillé `DT`.
3. **Comparer** : comparaison visuelle synchronisée de deux méthodes côte à côte (A vs B).
4. **Scénarios (Q)** : impact de la capacité $Q$ sur la distance, la flotte et le taux de remplissage.
5. **Résultats** : comparaison des distances, temps en échelle logarithmique et front de Pareto.
6. **Données** : distribution des demandes et Top 15 des villes par population.
7. **À propos** : formulation du problème et algorithmes comparés.

---

## Exécution locale & Déploiement MLOps

### 1. Lancer l'application R Shiny directement
```r
install.packages(c("shiny", "bslib", "leaflet", "dplyr", "DT", "plotly", "htmltools", "jsonlite"))
shiny::runApp("app.R")
```

### 2. Exécuter le pipeline complet (Python)
```bash
pip install -r requirements.txt
python generate_data.py
python fetch_road_distances.py
python solve.py
python fetch_road_geometry.py
python tests/test_solution.py
```

### 3. Déploiement conteneurisé (Docker)
```bash
docker build -t cvrp-app .
docker run -p 3838:3838 cvrp-app
# Accessible sur http://localhost:3838
```

### 4. Intégration Continue (GitHub Actions)
Le workflow [`.github/workflows/mlops.yml`](.github/workflows/mlops.yml) s'exécute automatiquement à chaque `push` / `pull_request` :
- Installation des dépendances Python (`requirements.txt`),
- Exécution du solveur (`solve.py`),
- Validation automatique des contraintes (`tests/test_solution.py`),
- Publication des artefacts (`results.csv`, `routes.csv`) et construction de l'image Docker.

---

## Structure du dépôt

| Fichier / Dossier | Rôle |
|---|---|
| `generate_data.py` | Génération des jeux de données réels (GeoNames `MA.zip`) |
| `fetch_road_distances.py` | Téléchargement des matrices de distances routières (OSRM) |
| `solve.py` | Solveur CVRP (Exacte DP, PPV, PPV + 2-opt, `verify_solution`) |
| `fetch_road_geometry.py` | Récupération des tracés routiers réels (OSRM) |
| `app.R` | Application interactive R Shiny (7 onglets) |
| `tests/test_solution.py` | Tests automatisés indépendants des contraintes CVRP |
| `.github/workflows/mlops.yml` | Pipeline CI/CD GitHub Actions |
| `Dockerfile` | Image Docker reproductible (Python + R Shiny) |
| `requirements.txt` | Dépendances Python |
| `params.json` | Paramètres et scénarios de capacité $Q$ |
| `customers_*.csv`, `dist_*.csv`, `results.csv`, `routes.csv`, `geometry.csv` | Données, matrices et résultats |
