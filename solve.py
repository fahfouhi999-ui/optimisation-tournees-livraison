"""CVRP : un dépôt, des camions de capacité Q, chaque client servi une seule fois,
on minimise la distance totale.
 - Méthode exacte (petit jeu) : (1) meilleur trajet TSP pour chaque groupe de clients
   qui rentre dans un camion (Held-Karp), (2) meilleure partition des clients en
   au plus K groupes (programmation dynamique sur les sous-ensembles).
 - Plus proche voisin : on remplit un camion en allant toujours au client le plus
   proche qui rentre encore ; quand plus rien ne rentre on retourne au dépôt.
 - PPV + 2-opt : amélioration de l'ordre dans chaque tournée (bonus)."""
import time, numpy as np, pandas as pd

ROAD_FACTOR = 1.25   # distance routière approx. = vol d'oiseau x 1.25

def dist_matrix(lat, lon):
    la, lo = np.radians(lat), np.radians(lon)
    dla = la[:, None] - la[None, :]; dlo = lo[:, None] - lo[None, :]
    a = np.sin(dla/2)**2 + np.cos(la)[:, None]*np.cos(la)[None, :]*np.sin(dlo/2)**2
    return 2*6371*np.arcsin(np.sqrt(a)) * ROAD_FACTOR

import os, json

def get_dist(path, df):
    """Distances routières réelles si dist_*.csv existe (fetch_road_distances.py), sinon approximation."""
    if os.path.exists(path):
        D = pd.read_csv(path, header=None).values.astype(float)
        return (D + D.T) / 2, "routières (OSRM)"
    print(f"ATTENTION : {path} introuvable -> distances approchées (vol d'oiseau x {ROAD_FACTOR}). Lancez fetch_road_distances.py")
    return dist_matrix(df.lat.values, df.lon.values), f"approx. (vol d'oiseau x {ROAD_FACTOR})"

def route_len(r, D):                      # r = [0, c1, c2, ..., 0]
    return sum(D[r[i], r[i+1]] for i in range(len(r) - 1))

def total_len(routes, D):
    return sum(route_len(r, D) for r in routes)

# ---------------- plus proche voisin ----------------
def nearest_neighbour(D, dem, Q):
    unvisited, routes = set(range(1, len(D))), []
    while unvisited:
        route, load, cur = [0], 0, 0
        while True:
            cand = [j for j in unvisited if load + dem[j] <= Q]
            if not cand: break
            nxt = min(cand, key=lambda j: D[cur, j])
            route.append(nxt); load += dem[nxt]; unvisited.remove(nxt); cur = nxt
        routes.append(route + [0])
    return routes

# ---------------- 2-opt ----------------
def two_opt(r, D):
    best, improved = r[:], True
    while improved:
        improved = False
        for i in range(1, len(best) - 2):
            for j in range(i + 1, len(best) - 1):
                new = best[:i] + best[i:j+1][::-1] + best[j+1:]
                if route_len(new, D) < route_len(best, D) - 1e-9:
                    best, improved = new, True
    return best

def nn_2opt(D, dem, Q):
    return [two_opt(r, D) for r in nearest_neighbour(D, dem, Q)]

# ---------------- méthode exacte ----------------
def exact_cvrp(D, dem, Q, K):
    n = len(D) - 1                                   # clients 0..n-1  <->  indices 1..n dans D
    N, INF = 1 << n, float("inf")
    load = [sum(dem[i+1] for i in range(n) if m >> i & 1) for m in range(N)]
    feas = [load[m] <= Q for m in range(N)]
    # (1) Held-Karp sur chaque groupe faisable
    dp = {}; par = {}
    for i in range(n):
        dp[(1 << i, i)] = D[0, i+1]; par[(1 << i, i)] = -1
    tsp = [INF] * N; last_of = [-1] * N; tsp[0] = 0
    for m in range(1, N):
        if not feas[m]: continue
        for l in range(n):
            if not (m >> l & 1) or (m, l) not in dp: continue
            for nx in range(n):
                if m >> nx & 1: continue
                m2 = m | (1 << nx)
                if not feas[m2]: continue
                v = dp[(m, l)] + D[l+1, nx+1]
                if v < dp.get((m2, nx), INF): dp[(m2, nx)] = v; par[(m2, nx)] = l
        c = [(dp[(m, l)] + D[l+1, 0], l) for l in range(n) if (m, l) in dp]
        if c: tsp[m], last_of[m] = min(c)
    def tour(m):
        l, out = last_of[m], []
        while l != -1:
            out.append(l + 1); m, l = m & ~(1 << l), par[(m, l)]
        return [0] + out[::-1] + [0]
    # (2) partition en au plus K groupes
    f = [[INF] * N for _ in range(K + 1)]; ch = [[0] * N for _ in range(K + 1)]
    for k in range(K + 1): f[k][0] = 0
    for k in range(1, K + 1):
        for m in range(1, N):
            low, sub, best, bs = m & -m, m, INF, 0
            while sub:
                if sub & low and feas[sub] and tsp[sub] < INF:
                    v = tsp[sub] + f[k-1][m ^ sub]
                    if v < best: best, bs = v, sub
                sub = (sub - 1) & m
            f[k][m], ch[k][m] = best, bs
    full = N - 1
    if f[K][full] == INF: return None
    routes, m, k = [], full, K
    while m:
        s = ch[k][m]; routes.append(tour(s)); m ^= s; k -= 1
    return routes

# ---------------- exécution : plusieurs scénarios de capacité ----------------
def run(jeu, csv, caps, default_q, methods):
    df = pd.read_csv(csv); D, src = get_dist(csv.replace("customers_", "dist_"), df); dem = df.demande.values
    total, res, rows = int(dem.sum()), [], []
    for Q in caps:
        K = -(-total // Q)                                   # flotte minimale (pour la méthode exacte)
        for name, f in methods.items():
            t0 = time.time(); routes = f(D, dem, Q, K)
            if routes is None and name.startswith("Exacte"): routes = f(D, dem, Q, K + 1)   # le rangement exact peut exiger 1 camion de plus
            dt = time.time() - t0
            if routes is None: continue
            res.append(dict(jeu=jeu, methode=name, capacite=Q, defaut=(Q == default_q), n_clients=len(df) - 1,
                            camions=len(routes), distance_km=round(total_len(routes, D), 1), temps_s=round(dt, 4),
                            taux_remplissage=round(100 * total / (len(routes) * Q), 1), distances=src))
            for t, r in enumerate(routes, 1):
                charge = int(sum(dem[j] for j in r))
                for o, j in enumerate(r):
                    rows.append(dict(jeu=jeu, methode=name, capacite=Q, camion=t, ordre=o, code=df.code[j],
                                     ville=df.ville[j], lat=df.lat[j], lon=df.lon[j],
                                     demande=int(dem[j]), charge_camion=charge))
    return res, rows

if __name__ == "__main__":
    nn  = lambda D, d, Q, K: nearest_neighbour(D, d, Q)
    nn2 = lambda D, d, Q, K: nn_2opt(D, d, Q)
    ex  = lambda D, d, Q, K: exact_cvrp(D, d, Q, K)
    P = json.load(open("params.json"))
    r1, t1 = run("petit", "customers_small.csv", [P["small"]["Q"]], P["small"]["Q"],
                 {"Exacte (DP)": ex, "Plus proche voisin": nn, "PPV + 2-opt": nn2})
    r2, t2 = run("grand", "customers_large.csv", [P["large"]["Q"]], P["large"]["Q"],
                 {"Plus proche voisin": nn, "PPV + 2-opt": nn2})
    out = pd.DataFrame(r1 + r2); out.to_csv("results.csv", index=False)
    pd.DataFrame(t1 + t2).to_csv("routes.csv", index=False)
    print(out.drop(columns=["n_clients", "distances"]).to_string(index=False))
