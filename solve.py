"""CVRP : un dépôt (Casablanca), camions de capacité Q, chaque ville servie une seule fois,
on minimise la distance routière totale.

Méthodes implémentées :
 - Exacte (DP, petit jeu uniquement) : Held-Karp par sous-ensemble faisable + partition
   optimale en au plus K + 1 camions par programmation dynamique.
 - Plus proche voisin (PPV) : heuristique gloutonne classique.
 - PPV + 2-opt : amélioration intra-tournée par inversions 2-opt."""
import json
import os
import time
import numpy as np
import pandas as pd

ROAD_FACTOR = 1.25


def dist_matrix(lat, lon):
    la, lo = np.radians(lat), np.radians(lon)
    dla = la[:, None] - la[None, :]
    dlo = lo[:, None] - lo[None, :]
    a = np.sin(dla / 2) ** 2 + np.cos(la)[:, None] * np.cos(la)[None, :] * np.sin(dlo / 2) ** 2
    return 2 * 6371 * np.arcsin(np.sqrt(a)) * ROAD_FACTOR


def get_dist(path, df):
    """Distances routières réelles si dist_*.csv existe, sinon approximation."""
    if os.path.exists(path):
        D = pd.read_csv(path, header=None).values.astype(float)
        D = (D + D.T) / 2.0
        np.fill_diagonal(D, 0.0)
        return D, "routières (OSRM)"
    print(f"ATTENTION : {path} introuvable -> approximation (vol d'oiseau x {ROAD_FACTOR}).")
    return dist_matrix(df.lat.values, df.lon.values), f"approx. (vol d'oiseau x {ROAD_FACTOR})"


def route_len(r, D):
    return sum(D[r[i], r[i + 1]] for i in range(len(r) - 1))


def total_len(routes, D):
    return sum(route_len(r, D) for r in routes)


def verify_solution(routes, n_clients, dem, Q, name):
    """Vérifie qu'aucune contrainte CVRP n'est violée."""
    seen = []
    for k, r in enumerate(routes, 1):
        assert r[0] == 0 and r[-1] == 0, f"{name}: tournée {k} mal fermée"
        inner = r[1:-1]
        load = sum(dem[j] for j in inner)
        assert load <= Q, f"{name}: capacité dépassée sur camion {k} ({load} > {Q})"
        seen.extend(inner)
    assert len(seen) == n_clients and set(seen) == set(range(1, n_clients + 1)), \
        f"{name}: clients servis invalides ({len(seen)} vs {n_clients})"


# ---------------- 1. Plus proche voisin (PPV) ----------------
def nearest_neighbour(D, dem, Q):
    unvisited = set(range(1, len(D)))
    routes = []
    while unvisited:
        route, load, cur = [0], 0, 0
        while True:
            cand = [j for j in unvisited if load + dem[j] <= Q]
            if not cand:
                break
            nxt = min(cand, key=lambda j: D[cur, j])
            route.append(nxt)
            load += dem[nxt]
            unvisited.remove(nxt)
            cur = nxt
        routes.append(route + [0])
    return routes


# ---------------- 2. 2-opt intra-tournée ----------------
def two_opt(r, D):
    best = r[:]
    n = len(best)
    if n <= 4:
        return best
    improved = True
    while improved:
        improved = False
        for i in range(1, n - 2):
            a, b = best[i - 1], best[i]
            dab = D[a, b]
            for j in range(i + 1, n - 1):
                c, d = best[j], best[j + 1]
                delta = (D[a, c] + D[b, d]) - (dab + D[c, d])
                if delta < -1e-9:
                    best[i:j + 1] = best[i:j + 1][::-1]
                    b = best[i]
                    dab = D[a, b]
                    improved = True
    return best


def nn_2opt(D, dem, Q):
    return [two_opt(r, D) for r in nearest_neighbour(D, dem, Q)]


# ---------------- 3. Méthode exacte (DP, petit jeu uniquement) ----------------
def exact_cvrp(D, dem, Q, K):
    n = len(D) - 1
    N, INF = 1 << n, float("inf")
    load = [sum(int(dem[i + 1]) for i in range(n) if m >> i & 1) for m in range(N)]
    feas = [load[m] <= Q for m in range(N)]

    # (1) Held-Karp sur chaque sous-ensemble faisable
    dp = {}
    par = {}
    for i in range(n):
        dp[(1 << i, i)] = D[0, i + 1]
        par[(1 << i, i)] = -1
    tsp = [INF] * N
    last_of = [-1] * N
    tsp[0] = 0
    for m in range(1, N):
        if not feas[m]:
            continue
        for l in range(n):
            if not (m >> l & 1) or (m, l) not in dp:
                continue
            for nx in range(n):
                if m >> nx & 1:
                    continue
                m2 = m | (1 << nx)
                if not feas[m2]:
                    continue
                v = dp[(m, l)] + D[l + 1, nx + 1]
                if v < dp.get((m2, nx), INF):
                    dp[(m2, nx)] = v
                    par[(m2, nx)] = l
        c = [(dp[(m, l)] + D[l + 1, 0], l) for l in range(n) if (m, l) in dp]
        if c:
            tsp[m], last_of[m] = min(c)

    def tour(m):
        l, out = last_of[m], []
        while l != -1:
            out.append(l + 1)
            m, l = m & ~(1 << l), par[(m, l)]
        return [0] + out[::-1] + [0]

    # (2) Partition optimale en au plus K_max camions (minimise la distance globale)
    k_max = min(n, K + 1)
    f = [[INF] * N for _ in range(k_max + 1)]
    ch = [[0] * N for _ in range(k_max + 1)]
    for k in range(k_max + 1):
        f[k][0] = 0
    for k in range(1, k_max + 1):
        for m in range(1, N):
            low, sub, best, bs = m & -m, m, INF, 0
            while sub:
                if sub & low and feas[sub] and tsp[sub] < INF:
                    v = tsp[sub] + f[k - 1][m ^ sub]
                    if v < best:
                        best, bs = v, sub
                sub = (sub - 1) & m
            f[k][m], ch[k][m] = best, bs

    full = N - 1
    best_k = min(range(1, k_max + 1), key=lambda k: f[k][full])
    if f[best_k][full] == INF:
        return None
    routes, m, k = [], full, best_k
    while m:
        s = ch[k][m]
        routes.append(tour(s))
        m ^= s
        k -= 1
    return routes


# ---------------- Exécution multi-scénarios ----------------
def run(jeu, csv, caps, default_q, methods):
    df = pd.read_csv(csv, encoding="utf-8")
    D, src = get_dist(csv.replace("customers_", "dist_"), df)
    dem = df.demande.values
    n_clients = len(df) - 1
    total = int(dem.sum())
    res, rows = [], []

    for Q in caps:
        K = -(-total // Q)
        for name, f in methods.items():
            t0 = time.perf_counter()
            routes = f(D, dem, Q, K)
            if routes is None and name.startswith("Exacte"):
                routes = f(D, dem, Q, K + 1)
            dt = time.perf_counter() - t0
            if routes is None:
                print(f"  [{jeu} Q={Q}] {name} : aucune solution faisable.")
                continue

            verify_solution(routes, n_clients, dem, Q, f"{jeu}|Q={Q}|{name}")
            # Trie les tournées par charge décroissante pour un affichage cohérent
            routes = sorted(routes, key=lambda r: (-sum(dem[j] for j in r), -route_len(r, D)))

            dist_tot = round(total_len(routes, D), 1)
            fill = round(100.0 * total / (len(routes) * Q), 1)
            res.append(dict(
                jeu=jeu, methode=name, capacite=Q, defaut=(Q == default_q),
                n_clients=n_clients, camions=len(routes), distance_km=dist_tot,
                temps_s=round(dt, 4), taux_remplissage=fill, distances=src,
            ))
            for t, r in enumerate(routes, 1):
                charge = int(sum(dem[j] for j in r))
                for o, j in enumerate(r):
                    rows.append(dict(
                        jeu=jeu, methode=name, capacite=Q, camion=t, ordre=o,
                        code=df.code[j], ville=df.ville[j], lat=df.lat[j], lon=df.lon[j],
                        demande=int(dem[j]), charge_camion=charge,
                    ))
            print(f"  [{jeu:5s} Q={Q:3d}] {name:26s} -> {len(routes):2d} camions, {dist_tot:8.1f} km, {fill:5.1f} %, {dt:.4f} s")
    return res, rows


if __name__ == "__main__":
    nn = lambda D, d, Q, K: nearest_neighbour(D, d, Q)
    nn2 = lambda D, d, Q, K: nn_2opt(D, d, Q)
    ex = lambda D, d, Q, K: exact_cvrp(D, d, Q, K)

    with open("params.json", encoding="utf-8") as f:
        P = json.load(f)

    small_caps = P["small"].get("scenarios", [P["small"]["Q"]])
    large_caps = P["large"].get("scenarios", [P["large"]["Q"]])

    print("=== Petit jeu ===")
    r1, t1 = run("petit", "customers_small.csv", small_caps, P["small"]["Q"], {
        "Exacte (DP)": ex,
        "Plus proche voisin": nn,
        "PPV + 2-opt": nn2,
    })

    print("\n=== Grand jeu ===")
    r2, t2 = run("grand", "customers_large.csv", large_caps, P["large"]["Q"], {
        "Plus proche voisin": nn,
        "PPV + 2-opt": nn2,
    })

    out = pd.DataFrame(r1 + r2)
    out.to_csv("results.csv", index=False, encoding="utf-8")
    pd.DataFrame(t1 + t2).to_csv("routes.csv", index=False, encoding="utf-8")
    print(f"\nTerminé : {len(out)} configurations enregistrées dans results.csv / routes.csv.")
