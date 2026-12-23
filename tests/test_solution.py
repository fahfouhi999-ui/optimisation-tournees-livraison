"""Tests indépendants de validation des contraintes CVRP sur results.csv et routes.csv."""
import json
import os
import sys
import pandas as pd

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def test_all():
    results = pd.read_csv(os.path.join(ROOT, "results.csv"), encoding="utf-8")
    routes = pd.read_csv(os.path.join(ROOT, "routes.csv"), encoding="utf-8")
    small = pd.read_csv(os.path.join(ROOT, "customers_small.csv"), encoding="utf-8")
    large = pd.read_csv(os.path.join(ROOT, "customers_large.csv"), encoding="utf-8")

    expected_clients = {
        "petit": set(small.loc[small["code"] != "DEP", "code"]),
        "grand": set(large.loc[large["code"] != "DEP", "code"]),
    }

    assert not results.empty, "results.csv est vide"
    assert not routes.empty, "routes.csv est vide"

    for row in results.itertuples(index=False):
        sub = routes[
            (routes["jeu"] == row.jeu)
            & (routes["methode"] == row.methode)
            & (routes["capacite"] == row.capacite)
        ]
        assert not sub.empty, f"Aucune tournée trouvée pour {row.jeu} | {row.methode} | Q={row.capacite}"

        camions = sub["camion"].unique()
        assert len(camions) == row.camions, (
            f"Nombre de camions incohérent ({len(camions)} vs {row.camions}) "
            f"pour {row.jeu} | {row.methode} | Q={row.capacite}"
        )

        served = []
        for k, g in sub.groupby("camion"):
            g = g.sort_values("ordre")
            codes = g["code"].tolist()
            assert codes[0] == "DEP" and codes[-1] == "DEP", (
                f"Tournée {k} mal fermée au dépôt ({row.jeu} | {row.methode} | Q={row.capacite})"
            )
            inner = codes[1:-1]
            load = int(g["demande"].sum())
            assert load <= row.capacite, (
                f"Capacité dépassée sur camion {k}: {load} > {row.capacite} "
                f"({row.jeu} | {row.methode})"
            )
            served.extend(inner)

        target = expected_clients[row.jeu]
        assert len(served) == len(target) and set(served) == target, (
            f"Clients servis invalides pour {row.jeu} | {row.methode} | Q={row.capacite}: "
            f"{len(served)} servis vs {len(target)} attendus"
        )

    print(f"OK : {len(results)} configurations CVRP vérifiées sans aucune violation de contrainte.")


if __name__ == "__main__":
    try:
        test_all()
    except AssertionError as exc:
        print(f"ÉCHEC : {exc}", file=sys.stderr)
        sys.exit(1)
