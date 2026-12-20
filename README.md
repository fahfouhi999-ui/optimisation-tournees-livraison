# Tournées de livraison au Maroc (CVRP)

Projet du module **Méthodes de Résolution des Systèmes Complexes** (ESTD Dakhla, 2026/2027).

Un dépôt à Casablanca, des camions de capacité limitée, des villes réelles du Maroc à livrer.
On minimise la distance totale et on compare :

- **Méthode exacte** (programmation dynamique), sur le petit jeu de 11 villes
- **Plus proche voisin**, avec une amélioration **2-opt**, sur les deux jeux (11 et 99 villes)

## Données

- Villes réelles et populations : base GeoNames
- Distances et routes : OSRM (OpenStreetMap)
- Demande en tonnes : hypothèse du projet, croissante avec le logarithme de la population

## Voir l'application (R uniquement)

1. Installer R et RStudio
2. Dans la console R :
   ```r
   install.packages(c("shiny", "leaflet", "dplyr", "ggplot2", "DT"))
   ```
3. Ouvrir `app.R`, puis **Session → Set Working Directory → To Source File Location**
4. Cliquer sur **Run App** (internet nécessaire pour la carte)

## Tout recalculer (Python + R)

```
pip install geonamescache pandas numpy
python generate_data.py
python fetch_road_distances.py
python solve.py
python fetch_road_geometry.py
```

Puis lancer l'application comme ci-dessus.

## Fichiers

| Fichier | Rôle |
|---|---|
| `generate_data.py` | crée les deux jeux de données |
| `fetch_road_distances.py` | télécharge les distances routières |
| `solve.py` | méthode exacte, plus proche voisin, 2-opt |
| `fetch_road_geometry.py` | télécharge la forme réelle des routes |
| `app.R` | application R Shiny |
| `results.csv`, `routes.csv`, `geometry.csv` | résultats utilisés par l'application |

## Auteurs

Hassane Boufassi, Mohamed El Fahfouhi, Mohamed Boutajine, Youunes Houussa.
Encadrante : Mme Asmae Yassine.
