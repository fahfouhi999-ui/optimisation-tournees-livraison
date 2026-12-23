# Dépendances : install.packages(c("shiny", "bslib", "leaflet", "dplyr", "DT", "plotly", "htmltools", "jsonlite"))
library(shiny)
library(bslib)
library(leaflet)
library(dplyr)
library(DT)
library(plotly)
library(htmltools)

# ------------------------------------------------------------------ données
if (!file.exists("routes.csv") || !file.exists("results.csv")) {
  stop("routes.csv ou results.csv introuvable : lancez  python solve.py  puis relancez l'application.")
}

routes  <- read.csv("routes.csv",  stringsAsFactors = FALSE, encoding = "UTF-8")
results <- read.csv("results.csv", stringsAsFactors = FALSE, encoding = "UTF-8")

req_res_cols <- c("jeu", "methode", "capacite", "defaut", "n_clients", "camions", "distance_km", "temps_s", "taux_remplissage")
req_rte_cols <- c("jeu", "methode", "capacite", "camion", "ordre", "code", "ville", "lat", "lon", "demande", "charge_camion")
if (!all(req_res_cols %in% names(results)) || !all(req_rte_cols %in% names(routes))) {
  stop("results.csv / routes.csv sont d'une ancienne version : relancez  python solve.py  puis relancez l'application.")
}

results$defaut <- as.logical(results$defaut)
results$capacite <- as.integer(results$capacite)
routes$capacite  <- as.integer(routes$capacite)

fichiers <- c(petit = "small", grand = "large")
cust <- lapply(fichiers, function(f) {
  read.csv(paste0("customers_", f, ".csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
})
Dm <- lapply(fichiers, function(f) {
  p <- paste0("dist_", f, ".csv")
  if (file.exists(p)) {
    D <- as.matrix(read.csv(p, header = FALSE))
    D <- (D + t(D)) / 2
    diag(D) <- 0
    D
  } else {
    NULL
  }
})

geo_pts <- if (file.exists("geometry.csv")) {
  g <- read.csv("geometry.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
  setNames(g$pts, g$key)
} else {
  character(0)
}
cache_ln <- new.env(parent = emptyenv())

# Ordre logique des méthodes (de la plus simple à la plus performante)
METH_ORDER <- c(
  "Exacte (DP)",
  "Plus proche voisin",
  "PPV + 2-opt"
)
order_methods <- function(ms) {
  ms <- unique(ms)
  idx <- match(ms, METH_ORDER)
  ms[order(ifelse(is.na(idx), 999L, idx), ms)]
}

# ------------------------------------------------------------------ utilitaires
get_line <- function(key) {
  if (exists(key, envir = cache_ln, inherits = FALSE)) {
    return(get(key, envir = cache_ln, inherits = FALSE))
  }
  p <- unname(geo_pts[key])
  if (length(p) == 0 || is.na(p) || p == "") return(NULL)
  xy <- do.call(rbind, strsplit(strsplit(p, ";", fixed = TRUE)[[1]], ",", fixed = TRUE))
  ln <- data.frame(lon = as.numeric(xy[, 1]), lat = as.numeric(xy[, 2]))
  assign(key, ln, envir = cache_ln)
  ln
}

hav <- function(la1, lo1, la2, lo2) {
  r <- pi / 180
  a <- sin((la2 - la1) * r / 2)^2 + cos(la1 * r) * cos(la2 * r) * sin((lo2 - lo1) * r / 2)^2
  2 * 6371 * asin(pmin(1, sqrt(a)))
}

truck_km <- function(jeu, code, lat, lon) {
  n <- length(code)
  if (n < 2) return(0)
  D <- Dm[[jeu]]
  if (!is.null(D)) {
    i <- match(code, cust[[jeu]]$code)
    sum(D[cbind(i[-n], i[-1])])
  } else {
    sum(hav(lat[-n], lon[-n], lat[-1], lon[-1])) * 1.25
  }
}

tours_of <- function(d, jj) {
  d %>%
    arrange(camion, ordre) %>%
    group_by(camion) %>%
    summarise(
      clients = sum(code != "DEP"),
      charge = first(charge_camion),
      capacite = first(capacite),
      distance_km = truck_km(jj, code, lat, lon),
      itineraire = paste(ville[code != "DEP"], collapse = " → "),
      .groups = "drop"
    ) %>%
    mutate(taux = round(100 * charge / capacite, 1))
}

fmt <- function(x, d = 0) {
  format(round(x, d), big.mark = " ", decimal.mark = ",", nsmall = d, trim = TRUE)
}

# Palette contrastée et entrelacée (les camions voisins ont des teintes bien distinctes)
PALETTE_BASE <- c(
  "#1D4ED8", "#DC2626", "#059669", "#D97706", "#7C3AED",
  "#0891B2", "#BE185D", "#4D7C0F", "#EA580C", "#4338CA",
  "#0F766E", "#991B1B", "#2563EB", "#CA8A04", "#C026D3",
  "#16A34A", "#0284C7", "#E11D48", "#65A30D", "#9333EA",
  "#334155", "#B45309", "#0D9488", "#DB2777", "#6D28D9"
)
cam_cols <- function(n) {
  if (n <= length(PALETTE_BASE)) {
    PALETTE_BASE[seq_len(n)]
  } else {
    raw <- hcl.colors(n, "Dark 3")
    # Entrelace les indices pour éviter les dégradés roses/rouges consécutifs
    step <- 7L
    while (step > 1L && (n %% step == 0L)) step <- step + 2L
    idx <- ((seq(0L, n - 1L) * step) %% n) + 1L
    raw[idx]
  }
}

METH_COLORS <- c(
  "Exacte (DP)"        = "#059669",
  "Plus proche voisin" = "#94A3B8",
  "PPV + 2-opt"        = "#2F5597"
)

# Fonds de carte 100 % gratuits, sans clé API (Esri & OpenStreetMap)
add_basemap <- function(m, fond_key, dark = FALSE) {
  choice <- if (fond_key == "Auto (thème)") {
    if (isTRUE(dark)) "Sombre" else "Clair"
  } else {
    fond_key
  }
  esri_attr <- "Tiles &copy; Esri &mdash; Esri, Garmin, GEBCO, NOAA"
  switch(
    choice,
    "Clair" = m %>%
      addTiles(
        urlTemplate = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}",
        attribution = esri_attr,
        options = tileOptions(maxZoom = 16)
      ) %>%
      addTiles(
        urlTemplate = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Reference/MapServer/tile/{z}/{y}/{x}",
        options = tileOptions(maxZoom = 16, pane = "tilePane")
      ),
    "Sombre" = m %>%
      addTiles(
        urlTemplate = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Dark_Gray_Base/MapServer/tile/{z}/{y}/{x}",
        attribution = esri_attr,
        options = tileOptions(maxZoom = 16)
      ) %>%
      addTiles(
        urlTemplate = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Dark_Gray_Reference/MapServer/tile/{z}/{y}/{x}",
        options = tileOptions(maxZoom = 16, pane = "tilePane")
      ),
    "Rues" = m %>% addProviderTiles(providers$OpenStreetMap),
    "Relief" = m %>% addProviderTiles(providers$Esri.WorldTopoMap),
    "Satellite" = m %>%
      addProviderTiles(providers$Esri.WorldImagery) %>%
      addTiles(
        urlTemplate = "https://server.arcgisonline.com/ArcGIS/rest/services/Reference/World_Boundaries_and_Places/MapServer/tile/{z}/{y}/{x}",
        options = tileOptions(maxZoom = 18)
      ),
    m %>% addProviderTiles(providers$OpenStreetMap)
  )
}

FOND_CHOICES <- c("Auto (thème)", "Clair", "Rues", "Relief", "Satellite", "Sombre")

BLEU <- "#2F5597"

# Style Plotly adaptatif au mode clair / sombre
plotly_theme <- function(p, dark = FALSE, margin = list(t = 24, r = 20, b = 45, l = 55)) {
  fg <- if (isTRUE(dark)) "#E2E8F0" else "#1E293B"
  grid <- if (isTRUE(dark)) "rgba(148,163,184,0.18)" else "rgba(100,116,139,0.16)"
  p %>% layout(
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor  = "rgba(0,0,0,0)",
    font = list(color = fg, family = "Segoe UI, system-ui, sans-serif", size = 12),
    xaxis = list(gridcolor = grid, zerolinecolor = grid, color = fg),
    yaxis = list(gridcolor = grid, zerolinecolor = grid, color = fg),
    margin = margin
  )
}

# Icône SVG légère (zéro dépendance externe)
svg_icon <- function(path_d, size = 24) {
  HTML(sprintf(
    '<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round">%s</svg>',
    size, size, path_d
  ))
}

ICON_ROUTE <- svg_icon('<circle cx="6" cy="19" r="3"/><path d="M9 19h8.5a3.5 3.5 0 0 0 0-7h-11a3.5 3.5 0 0 1 0-7H15"/><circle cx="18" cy="5" r="3"/>')
ICON_TRUCK <- svg_icon('<rect x="1" y="3" width="15" height="13" rx="1"/><polygon points="16 8 20 8 23 11 23 16 16 16 16 8"/><circle cx="5.5" cy="18.5" r="2.5"/><circle cx="18.5" cy="18.5" r="2.5"/>')
ICON_BOX   <- svg_icon('<path d="M21 16V8a2 2 0 0 0-1-1.73l-7-4a2 2 0 0 0-2 0l-7 4A2 2 0 0 0 3 8v8a2 2 0 0 0 1 1.73l7 4a2 2 0 0 0 2 0l7-4A2 2 0 0 0 21 16z"/><polyline points="3.27 6.96 12 12.01 20.73 6.96"/><line x1="12" y1="22.08" x2="12" y2="12"/>')
ICON_CLOCK <- svg_icon('<circle cx="12" cy="12" r="10"/><polyline points="12 6 12 12 16 14"/>')

# ------------------------------------------------------------------ carte Leaflet
count_real_routes <- function(d, show) {
  if (length(geo_pts) == 0 || length(show) == 0) return(0L)
  keys <- vapply(show, function(k) {
    dk <- d[d$camion == k, ]
    paste(dk$jeu[1], dk$methode[1], dk$capacite[1], k, sep = "|")
  }, character(1))
  sum(keys %in% names(geo_pts))
}

make_map <- function(d, tr, jeu, camions, real, fond_key, labels, dark = FALSE, bounds_df = NULL) {
  tous <- sort(unique(d$camion))
  cols <- setNames(cam_cols(length(tous)), tous)
  show <- if (is.null(camions) || length(camions) == 0 || "Tous" %in% camions) {
    tous
  } else {
    intersect(as.integer(camions), tous)
  }
  if (length(show) == 0) show <- tous

  m <- leaflet() %>% add_basemap(fond_key, dark = isTRUE(dark))

  # Tracés des tournées
  route_weight <- if (length(show) > 15) 3 else 4
  route_opacity <- if (length(show) > 15) 0.72 else 0.85

  for (k in show) {
    dk <- d %>% filter(camion == k) %>% arrange(ordre)
    key <- paste(dk$jeu[1], dk$methode[1], dk$capacite[1], k, sep = "|")
    ln <- if (isTRUE(real)) get_line(key) else NULL
    is_real <- !is.null(ln)
    if (!is_real) ln <- data.frame(lon = dk$lon, lat = dk$lat)
    i <- tr[tr$camion == k, ]
    tip <- HTML(sprintf(
      "<b>Camion %d</b> (%s)<br>%d villes · %d / %d t (%s %%)<br>%s km",
      k, if (is_real) "tracé routier réel" else "ligne directe",
      i$clients, i$charge, i$capacite, fmt(i$taux, 1), fmt(i$distance_km, 1)
    ))
    m <- m %>% addPolylines(
      lng = ln$lon, lat = ln$lat,
      color = cols[[as.character(k)]],
      weight = route_weight,
      opacity = route_opacity,
      dashArray = if (isTRUE(real) && !is_real) "6, 6" else NULL,
      label = tip,
      highlightOptions = highlightOptions(weight = 7, opacity = 1, bringToFront = TRUE)
    )
  }

  # Marqueurs clients (taille adaptée au nombre de villes pour éviter la surcharge)
  cl <- d %>% filter(code != "DEP", camion %in% show)
  cl$pop <- cust[[jeu]]$population[match(cl$code, cust[[jeu]]$code)]
  cl$col <- unname(cols[as.character(cl$camion)])
  cl$ville_esc <- htmlEscape(cl$ville)
  cl$pp <- sprintf(
    "<b>%s</b><br>Camion <b>%d</b> · arrêt n°%d<br>Demande : <b>%d t</b><br>Population : %s",
    cl$ville_esc, cl$camion, cl$ordre, cl$demande, fmt(cl$pop)
  )
  cl$tip <- sprintf("%s (%d t) — Camion %d", cl$ville, cl$demande, cl$camion)

  show_perm_labels <- isTRUE(labels) && nrow(cl) <= 30
  rad <- if (nrow(cl) > 100) {
    ~2.5 + demande * 0.45
  } else {
    ~4.2 + demande * 0.78
  }
  stroke_w <- if (nrow(cl) > 100) 0.9 else 1.5

  m <- m %>% addCircleMarkers(
    data = cl, lng = ~lon, lat = ~lat,
    radius = rad,
    color = if (isTRUE(dark)) "#0F172A" else "white",
    weight = stroke_w,
    fillColor = ~col,
    fillOpacity = 0.92,
    popup = ~pp,
    label = ~tip,
    labelOptions = labelOptions(
      noHide = show_perm_labels,
      direction = "auto",
      textsize = if (show_perm_labels) "11px" else "12px",
      style = list("font-weight" = "500")
    )
  )

  # Dépôt Casablanca
  dep <- d %>% filter(code == "DEP") %>% slice(1)
  m <- m %>% addCircleMarkers(
    lng = dep$lon, lat = dep$lat,
    radius = if (nrow(cl) > 100) 9 else 12,
    color = "white", weight = 2.8,
    fillColor = if (isTRUE(dark)) "#F59E0B" else "#0F172A",
    fillOpacity = 1,
    popup = HTML("<b>Dépôt : Casablanca</b><br>Point de départ et de retour de tous les camions."),
    label = "Dépôt : Casablanca",
    labelOptions = labelOptions(permanent = TRUE, direction = "top", textsize = "11px")
  )

  # Légende compacte (défilante via CSS si beaucoup de camions)
  leg_idx <- match(show, tr$camion)
  leg_labels <- sprintf("C%d · %d t · %s km", show, tr$charge[leg_idx], fmt(tr$distance_km[leg_idx], 0))
  m <- m %>% addLegend(
    "bottomright",
    colors = unname(cols[as.character(show)]),
    opacity = 0.95,
    title = sprintf("Tournées (%d)", length(show)),
    labels = leg_labels
  )

  bdf <- if (!is.null(bounds_df)) bounds_df else cl
  lats <- c(bdf$lat, dep$lat)
  lons <- c(bdf$lon, dep$lon)
  m %>% fitBounds(min(lons), min(lats), max(lons), max(lats))
}

# ------------------------------------------------------------------ thème & CSS
n_small_lbl <- nrow(cust$petit) - 1
n_large_lbl <- nrow(cust$grand) - 1

theme <- bs_theme(
  version = 5,
  primary = BLEU,
  secondary = "#334155",
  base_font = font_collection("Segoe UI", "system-ui", "Arial", "sans-serif"),
  heading_font = font_collection("Georgia", "Times New Roman", "serif")
)

css <- "
  .card {
    border: 1px solid var(--bs-border-color);
    box-shadow: 0 3px 12px rgba(0, 0, 0, .06);
    border-radius: 0.75rem;
  }
  .card-header {
    font-weight: 600;
    background-color: var(--bs-tertiary-bg);
    border-bottom: 1px solid var(--bs-border-color);
  }
  .bslib-value-box {
    border-radius: 0.75rem;
    box-shadow: 0 3px 12px rgba(0, 0, 0, .07);
  }
  .bslib-value-box .value-box-value {
    font-size: 1.72rem;
    font-weight: 700;
    line-height: 1.15;
  }
  .bslib-value-box .value-box-title {
    font-size: 0.85rem;
    text-transform: uppercase;
    letter-spacing: 0.04em;
    opacity: 0.9;
  }
  .navbar-brand {
    font-family: Georgia, serif;
    font-weight: 700;
    letter-spacing: 0.01em;
  }
  /* ---- Barre latérale moderne & compacte ---- */
  .bslib-sidebar-layout > .sidebar {
    background-color: var(--bs-tertiary-bg);
    border-right: 1px solid var(--bs-border-color);
  }
  .bslib-sidebar-layout > .sidebar > .sidebar-content {
    padding: 0.9rem 0.95rem 0.85rem;
    gap: 0.35rem;
  }
  .sb-section {
    font-size: 0.69rem;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 0.08em;
    color: var(--bs-secondary-color);
    margin: 0.45rem 0 0.25rem;
  }
  .sb-section:first-child { margin-top: 0.05rem; }
  .sb-hr {
    height: 1px;
    background: var(--bs-border-color);
    margin: 0.45rem 0 0.3rem;
    opacity: 0.8;
  }
  .sidebar .shiny-input-container { margin-bottom: 0.45rem !important; }
  .sidebar .control-label,
  .sidebar .form-label {
    font-size: 0.80rem;
    font-weight: 600;
    color: var(--bs-body-color);
    margin-bottom: 0.22rem;
  }
  .sidebar .form-select,
  .sidebar .selectize-input {
    border-radius: 0.55rem !important;
    font-size: 0.85rem;
    padding-top: 0.36rem;
    padding-bottom: 0.36rem;
    border-color: var(--bs-border-color);
    box-shadow: 0 1px 2px rgba(0, 0, 0, .03);
  }
  .sidebar .form-select:focus,
  .sidebar .selectize-input.focus {
    border-color: #2F5597 !important;
    box-shadow: 0 0 0 3px rgba(47, 85, 151, .16) !important;
  }
  /* Sélecteur segmenté pour le jeu de données */
  #jeu .shiny-options-group {
    display: grid;
    grid-template-columns: 1fr 1fr;
    gap: 4px;
    background: var(--bs-body-bg);
    border: 1px solid var(--bs-border-color);
    border-radius: 0.6rem;
    padding: 3px;
  }
  #jeu .radio-inline,
  #jeu .radio {
    margin: 0 !important;
    padding: 0 !important;
  }
  #jeu label {
    display: flex;
    align-items: center;
    justify-content: center;
    text-align: center;
    cursor: pointer;
    padding: 0.38rem 0.3rem;
    border-radius: 0.44rem;
    font-size: 0.79rem;
    font-weight: 600;
    color: var(--bs-secondary-color);
    transition: all 0.15s ease;
    margin: 0;
  }
  #jeu input[type='radio'] {
    position: absolute;
    opacity: 0;
    pointer-events: none;
  }
  #jeu label:has(input:checked) {
    background: #2F5597;
    color: #FFFFFF;
    box-shadow: 0 1px 4px rgba(47, 85, 151, .30);
  }
  #jeu label:hover:not(:has(input:checked)) {
    background: var(--bs-tertiary-bg);
    color: var(--bs-body-color);
  }
  /* Interrupteurs compacts */
  .sidebar .bslib-input-switch {
    margin-bottom: 0.3rem !important;
  }
  .sidebar .bslib-input-switch .form-check-label {
    font-size: 0.82rem;
    font-weight: 500;
  }
  .geo-badge {
    display: flex;
    align-items: center;
    gap: 7px;
    font-size: 0.76rem;
    font-weight: 600;
    padding: 0.38rem 0.62rem;
    border-radius: 0.5rem;
    background-color: var(--bs-body-bg);
    border: 1px solid var(--bs-border-color);
    color: var(--bs-body-color);
    margin-top: 0.15rem;
  }
  .geo-dot {
    width: 8px;
    height: 8px;
    border-radius: 50%;
    flex-shrink: 0;
    background: #94A3B8;
  }
  .geo-dot.ok   { background: #059669; box-shadow: 0 0 0 3px rgba(5, 150, 105, .18); }
  .geo-dot.warn { background: #D97706; box-shadow: 0 0 0 3px rgba(217, 119, 6, .18); }
  .sb-export-row {
    display: grid;
    grid-template-columns: 1fr 1fr;
    gap: 6px;
    margin-top: 0.15rem;
  }
  .sb-export-row .btn {
    font-size: 0.78rem;
    font-weight: 600;
    padding: 0.40rem 0.45rem;
    border-radius: 0.5rem;
    white-space: nowrap;
  }
  .note {
    font-size: 0.82rem;
    color: var(--bs-secondary-color);
    line-height: 1.4;
  }
  .fill-wrap {
    display: flex;
    align-items: center;
    gap: 8px;
    min-width: 120px;
  }
  .fill-track {
    flex: 1;
    height: 9px;
    border-radius: 99px;
    background: rgba(148, 163, 184, 0.28);
    overflow: hidden;
  }
  .fill-bar {
    height: 100%;
    border-radius: 99px;
    background: #2F5597;
  }
  .fill-lbl {
    font-size: 0.84rem;
    font-weight: 600;
    min-width: 46px;
    text-align: right;
    font-variant-numeric: tabular-nums;
  }
  .itin-trunc {
    max-width: 480px;
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
    cursor: pointer;
  }
  .itin-box {
    padding: 0.75rem 1rem;
    background: var(--bs-tertiary-bg);
    border: 1px solid var(--bs-border-color);
    border-left: 4px solid #2F5597;
    border-radius: 0.6rem;
    margin-top: 0.65rem;
    font-size: 0.88rem;
    line-height: 1.55;
  }
  /* Empêche la légende Leaflet de déborder quand il y a beaucoup de camions */
  .leaflet .info.legend {
    max-height: 240px;
    overflow-y: auto;
    font-size: 11px;
    line-height: 1.45;
    padding: 6px 9px;
    background: rgba(255, 255, 255, 0.92);
    color: #1E293B;
    border-radius: 8px;
    box-shadow: 0 2px 8px rgba(0, 0, 0, 0.16);
  }
  .leaflet .info.legend i {
    width: 12px;
    height: 12px;
    margin-top: 2px;
    border-radius: 3px;
  }
  .cmp-banner {
    border-radius: 0.65rem;
    padding: 0.65rem 1rem;
    font-weight: 600;
    text-align: center;
    margin-bottom: 0.75rem;
    border: 1px solid var(--bs-border-color);
    background-color: var(--bs-tertiary-bg);
  }
  .cmp-banner.better { border-left: 5px solid #059669; }
  .cmp-banner.worse  { border-left: 5px solid #D97706; }
  .cmp-banner.equal  { border-left: 5px solid #2F5597; }
  .small-stat {
    display: flex;
    justify-content: space-around;
    gap: 0.5rem;
    flex-wrap: wrap;
    padding: 0.5rem 0.75rem;
    background: var(--bs-tertiary-bg);
    border: 1px solid var(--bs-border-color);
    border-radius: 0.6rem;
    margin-bottom: 0.85rem;
    font-size: 0.88rem;
  }
  .small-stat .st-val { font-weight: 700; font-size: 1.05rem; display: block; text-align: center; }
  .small-stat .st-lbl { font-size: 0.75rem; color: var(--bs-secondary-color); text-transform: uppercase; letter-spacing: 0.03em; }
  /* Adapte les tableaux DT au thème sombre */
  [data-bs-theme='dark'] .dataTables_wrapper,
  [data-bs-theme='dark'] table.dataTable,
  [data-bs-theme='dark'] table.dataTable th,
  [data-bs-theme='dark'] table.dataTable td,
  [data-bs-theme='dark'] .dataTables_info,
  [data-bs-theme='dark'] .dataTables_length label,
  [data-bs-theme='dark'] .dataTables_filter label,
  [data-bs-theme='dark'] .dataTables_paginate .paginate_button {
    color: var(--bs-body-color) !important;
  }
  [data-bs-theme='dark'] .dataTables_filter input,
  [data-bs-theme='dark'] .dataTables_length select {
    background-color: var(--bs-body-bg);
    color: var(--bs-body-color);
    border: 1px solid var(--bs-border-color);
  }
  [data-bs-theme='dark'] table.dataTable tbody tr {
    background-color: transparent !important;
  }
  [data-bs-theme='dark'] .leaflet .info.legend {
    background: rgba(15, 23, 42, 0.90);
    color: #E2E8F0;
  }
"

# ------------------------------------------------------------------ interface
init_caps_s <- sort(unique(results$capacite[results$jeu == "petit"]))
init_def_s  <- results$capacite[results$jeu == "petit" & results$defaut][1]
if (is.na(init_def_s)) init_def_s <- init_caps_s[1]
init_meths_s <- order_methods(results$methode[results$jeu == "petit" & results$capacite == init_def_s])

ui <- page_navbar(
  title = "Tournées de livraison · CVRP au Maroc",
  id = "nav",
  theme = theme,
  fillable = FALSE,
  header = tags$head(tags$style(HTML(css))),
  sidebar = sidebar(
    width = 290,
    div(class = "sb-section", "Données & résolution"),
    radioButtons(
      "jeu", label = NULL,
      choices = setNames(
        c("petit", "grand"),
        c(
          sprintf("Petit · %d", n_small_lbl),
          sprintf("Grand · %d", n_large_lbl)
        )
      ),
      selected = "petit",
      inline = TRUE
    ),
    layout_columns(
      col_widths = c(5, 7), gap = "0.45rem", fill = FALSE,
      selectInput("capacite", "Capacité (Q)", choices = setNames(init_caps_s, paste(init_caps_s, "t")), selected = init_def_s),
      selectInput("fond", "Fond de carte", choices = FOND_CHOICES, selected = "Auto (thème)")
    ),
    selectInput("methode", "Méthode de résolution", choices = init_meths_s, selected = init_meths_s[1]),
    selectizeInput("camions", "Camions à afficher", choices = "Tous", selected = "Tous", multiple = TRUE,
                   options = list(placeholder = "Tous les camions")),
    div(class = "sb-hr"),
    div(class = "sb-section", "Affichage"),
    input_switch("real", "Tracés routiers réels (OSRM)", value = TRUE),
    input_switch("labels", "Noms des villes (≤ 30)", value = TRUE),
    uiOutput("geo_note"),
    div(class = "sb-hr"),
    div(class = "sb-section", "Exporter (CSV)"),
    div(
      class = "sb-export-row",
      downloadButton("dl", "Tournées", class = "btn-primary"),
      downloadButton("dl_res", "Synthèse", class = "btn-outline-secondary")
    )
  ),

  nav_panel(
    "Carte",
    uiOutput("kpis"),
    card(
      card_header(uiOutput("map_title")),
      card_body(padding = 0, leafletOutput("map", height = 560))
    )
  ),

  nav_panel(
    "Tournées",
    uiOutput("tours_summary"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header(
          div(class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
              span("Charge et capacité libre (t)"),
              span(class = "note mb-0", "Couleur = charge · Gris = capacité libre"))
        ),
        uiOutput("plot_charge_ui")
      ),
      card(
        card_header("Distance parcourue par camion (km)"),
        uiOutput("plot_truck_dist_ui")
      )
    ),
    card(
      card_header(
        div(class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
            span("Détail de chaque camion"),
            span(class = "note mb-0", "Cliquez sur une ligne pour afficher l'itinéraire complet"))
      ),
      DTOutput("tab_camions"),
      uiOutput("selected_itin")
    )
  ),

  nav_panel(
    "Comparer",
    layout_columns(
      col_widths = c(5, 5, 2), fill = FALSE,
      selectInput("cmp_a", "Méthode A", choices = init_meths_s, selected = init_meths_s[1]),
      selectInput("cmp_b", "Méthode B", choices = init_meths_s, selected = init_meths_s[length(init_meths_s)]),
      checkboxInput("cmp_sync", "Même cadrage", TRUE)
    ),
    uiOutput("cmp_diff"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header(uiOutput("hdr_a")), card_body(padding = 0, leafletOutput("map_a", height = 470))),
      card(card_header(uiOutput("hdr_b")), card_body(padding = 0, leafletOutput("map_b", height = 470)))
    ),
    card(card_header("Comparaison chiffrée"), DTOutput("tab_cmp"))
  ),

  nav_panel(
    "Scénarios (Q)",
    p(class = "note", "Impact de la capacité Q des camions sur la distance totale, la taille de la flotte et le taux de remplissage moyen (toutes méthodes confondues sur le jeu sélectionné)."),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Distance totale selon Q (km)"), plotlyOutput("plot_sc_dist", height = 340)),
      card(card_header("Nombre de camions selon Q"), plotlyOutput("plot_sc_trucks", height = 340))
    ),
    card(card_header("Taux de remplissage moyen selon Q (%)"), plotlyOutput("plot_sc_fill", height = 300)),
    card(card_header("Tableau des scénarios"), DTOutput("tab_sc"))
  ),

  nav_panel(
    "Résultats",
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Distance totale (km)"), plotlyOutput("plot_dist", height = 340)),
      card(card_header("Temps de calcul (s, échelle log)"), plotlyOutput("plot_temps", height = 340))
    ),
    card(card_header("Compromis qualité / temps (front de Pareto)"), plotlyOutput("plot_pareto", height = 330)),
    card(card_header("Synthèse des méthodes (scénario sélectionné)"), DTOutput("tab_res"))
  ),

  nav_panel(
    "Données",
    uiOutput("data_kpis"),
    layout_columns(
      col_widths = c(5, 7),
      card(card_header("Distribution des demandes (tonnes)"), plotlyOutput("plot_dem_hist", height = 300)),
      card(card_header("Top 15 villes par population"), plotlyOutput("plot_top_cities", height = 300))
    ),
    card(card_header("Villes clientes et demandes"), DTOutput("tab_data")),
    p(class = "note", "Sources : villes et populations issues de GeoNames (MA.zip). Demande : 1 à 10 t, croissante avec le logarithme de la population (hypothèse du projet). Dépôt : Casablanca.")
  ),

  nav_panel(
    "À propos",
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Formulation du problème (CVRP)"),
        card_body(
          p("Un dépôt unique à ", strong("Casablanca"), " dessert des villes marocaines à l'aide d'une flotte de camions identiques de capacité ", strong("Q"), " tonnes."),
          p("Chaque ville est visitée exactement une fois, la charge de chaque camion ne dépasse pas Q, et l'objectif est de ", strong("minimiser la distance routière totale"), " parcourue."),
          h6("Données réelles utilisées"),
          tags$ul(
            tags$li(strong(sprintf("Petit jeu : %d villes", n_small_lbl)), " — permet de calculer l'optimum exact par programmation dynamique."),
            tags$li(strong(sprintf("Grand jeu : %d villes", n_large_lbl)), " — toutes les villes peuplées du Maroc issues de GeoNames (MA.zip), la méthode exacte est impraticable (complexité exponentielle)."),
            tags$li(strong("Distances routières :"), " matrice réelle OSRM (OpenStreetMap) téléchargée par blocs."),
            tags$li(strong("Demandes :"), " synthétiques (1 à 10 t), proportionnelles au logarithme de la population.")
          )
        )
      ),
      card(
        card_header("Algorithmes comparés"),
        card_body(
          tags$ul(
            tags$li(strong("Exacte (DP) :"), " Held-Karp par sous-ensemble faisable puis partition optimale en au plus K + 1 camions (petit jeu uniquement)."),
            tags$li(strong("Plus proche voisin (PPV) :"), " heuristique gloutonne ajoutant toujours le client faisable le plus proche."),
            tags$li(strong("PPV + 2-opt :"), " inversion de segments à l'intérieur de chaque tournée pour décroiser les routes et réduire la distance.")
          ),
          hr(),
          p(class = "note mb-0", "ESTD Dakhla · Filière Science des Données et Systèmes Intelligents · Module : Méthodes de Résolution des Systèmes Complexes · 2026/2027.")
        )
      )
    )
  ),

  nav_spacer(),
  nav_item(tags$a("GitHub", class = "nav-link", href = "https://github.com/fahfouhi999-ui/optimisation-tournees-livraison", target = "_blank")),
  nav_item(input_dark_mode(id = "mode", mode = "light"))
)

# ------------------------------------------------------------------ serveur
server <- function(input, output, session) {

  is_dark <- reactive(identical(input$mode, "dark"))

  # Mise à jour propre de Q quand le jeu change
  observeEvent(input$jeu, {
    rj <- results %>% filter(jeu == input$jeu)
    caps <- sort(unique(rj$capacite))
    def_q <- rj$capacite[rj$defaut][1]
    if (is.na(def_q)) def_q <- caps[1]
    updateSelectInput(
      session, "capacite",
      choices = setNames(caps, paste(caps, "t")),
      selected = def_q
    )
  }, ignoreInit = TRUE)

  # Scénario actif (toutes méthodes pour jeu + capacite)
  res_j_all <- reactive({
    results %>% filter(jeu == input$jeu)
  })

  res_j <- reactive({
    req(input$capacite)
    cap <- as.integer(input$capacite)
    df <- results %>% filter(jeu == input$jeu, capacite == cap)
    req(nrow(df) > 0)
    ord <- order_methods(df$methode)
    df %>% arrange(match(methode, ord))
  })

  methodes <- reactive(order_methods(res_j()$methode))

  # Synchronise les sélecteurs de méthode sans flash ni valeur obsolète
  observeEvent(methodes(), {
    ms <- methodes()
    cur_m <- isolate(input$methode)
    sel_m <- if (!is.null(cur_m) && cur_m %in% ms) cur_m else ms[1]
    updateSelectInput(session, "methode", choices = ms, selected = sel_m)

    cur_a <- isolate(input$cmp_a)
    cur_b <- isolate(input$cmp_b)
    sel_a <- if (!is.null(cur_a) && cur_a %in% ms) cur_a else ms[1]
    sel_b <- if (!is.null(cur_b) && cur_b %in% ms) cur_b else ms[length(ms)]
    updateSelectInput(session, "cmp_a", choices = ms, selected = sel_a)
    updateSelectInput(session, "cmp_b", choices = ms, selected = sel_b)
  })

  cur_res <- reactive({
    req(input$methode, input$capacite)
    df <- res_j() %>% filter(methode == input$methode)
    req(nrow(df) == 1)
    df
  })

  sel <- reactive({
    req(input$methode, input$capacite)
    cap <- as.integer(input$capacite)
    d <- routes %>% filter(jeu == input$jeu, capacite == cap, methode == input$methode)
    req(nrow(d) > 0)
    d
  })

  tours <- reactive(tours_of(sel(), input$jeu))

  observeEvent(sel(), {
    tous <- sort(unique(sel()$camion))
    updateSelectizeInput(
      session, "camions",
      choices = c("Tous", as.character(tous)),
      selected = "Tous",
      server = FALSE
    )
  })

  shown_trucks <- reactive({
    tous <- sort(unique(sel()$camion))
    c_in <- input$camions
    if (is.null(c_in) || length(c_in) == 0 || "Tous" %in% c_in) tous
    else intersect(as.integer(c_in), tous)
  })

  output$geo_note <- renderUI({
    d <- sel()
    sh <- shown_trucks()
    if (length(sh) == 0) sh <- sort(unique(d$camion))
    if (!isTRUE(input$real)) {
      return(div(class = "geo-badge", span(class = "geo-dot"), span("Mode lignes directes")))
    }
    if (length(geo_pts) == 0) {
      return(div(class = "geo-badge", span(class = "geo-dot warn"), span("geometry.csv absent")))
    }
    n_real <- count_real_routes(d, sh)
    n_tot  <- length(sh)
    if (n_real == n_tot) {
      div(class = "geo-badge", span(class = "geo-dot ok"), span(sprintf("%d / %d tracés réels OSRM", n_real, n_tot)))
    } else if (n_real > 0) {
      div(class = "geo-badge", span(class = "geo-dot warn"), span(sprintf("%d / %d tracés réels", n_real, n_tot)))
    } else {
      div(class = "geo-badge", span(class = "geo-dot warn"), span("Lignes directes (pas de géométrie)"))
    }
  })

  # ---- indicateurs KPI
  output$kpis <- renderUI({
    r <- cur_res()
    all_r <- res_j()
    best <- min(all_r$distance_km)
    gap <- (r$distance_km / best - 1) * 100
    sub <- if (grepl("^Exacte", r$methode)) {
      "solution optimale prouvée"
    } else if (abs(gap) < 0.05) {
      "meilleure méthode testée"
    } else {
      sprintf("+%s %% vs meilleure méthode", fmt(gap, 1))
    }
    layout_columns(
      col_widths = c(3, 3, 3, 3), fill = FALSE,
      value_box("Distance totale", paste(fmt(r$distance_km, 1), "km"), p(sub), showcase = ICON_ROUTE, theme = "primary"),
      value_box("Camions", r$camions, p(sprintf("capacité Q = %d t", r$capacite)), showcase = ICON_TRUCK, theme = "secondary"),
      value_box("Remplissage moyen", paste0(fmt(r$taux_remplissage, 1), " %"), p(sprintf("%d villes livrées", r$n_clients)), showcase = ICON_BOX, theme = "primary"),
      value_box("Temps de calcul", paste(fmt(r$temps_s, 4), "s"), p(r$methode), showcase = ICON_CLOCK, theme = "secondary")
    )
  })

  output$map_title <- renderUI({
    r <- cur_res()
    sh <- shown_trucks()
    n_tot <- r$camions
    txt <- if (length(sh) == 0 || length(sh) == n_tot) {
      sprintf("%s — %d camions (Q = %d t)", r$methode, n_tot, r$capacite)
    } else {
      sprintf("%s — %d / %d camions affichés (Q = %d t)", r$methode, length(sh), n_tot, r$capacite)
    }
    span(txt)
  })

  output$map <- renderLeaflet({
    make_map(sel(), tours(), input$jeu, input$camions, input$real, input$fond, input$labels, is_dark())
  })

  # ---- onglet Tournées
  output$tours_summary <- renderUI({
    t <- tours()
    div(
      class = "small-stat",
      div(span(class = "st-val", paste(fmt(mean(t$distance_km), 1), "km")), span(class = "st-lbl", "Distance moyenne / camion")),
      div(span(class = "st-val", paste(fmt(min(t$distance_km), 1), "–", fmt(max(t$distance_km), 1), "km")), span(class = "st-lbl", "Min – Max")),
      div(span(class = "st-val", paste0(fmt(mean(t$taux), 1), " %")), span(class = "st-lbl", "Remplissage moyen")),
      div(span(class = "st-val", paste0(fmt(min(t$taux), 1), " %")), span(class = "st-lbl", "Camion le moins rempli")),
      div(span(class = "st-val", fmt(mean(t$clients), 1)), span(class = "st-lbl", "Villes moy. / camion"))
    )
  })

  output$tab_camions <- renderDT({
    t <- tours()
    cols <- setNames(cam_cols(nrow(t)), sort(t$camion))
    t_disp <- t %>%
      mutate(
        camion_lbl = sprintf("Camion %d", camion),
        fill_color = unname(cols[as.character(camion)]),
        remplissage_html = sprintf(
          '<div class="fill-wrap"><div class="fill-track"><div class="fill-bar" style="width:%.1f%%;background:%s;"></div></div><span class="fill-lbl">%s %%</span></div>',
          pmin(100, pmax(0, taux)), fill_color, fmt(taux, 1)
        ),
        itin_html = sprintf(
          '<div class="itin-trunc" title="%s">%s</div>',
          htmlEscape(itineraire), htmlEscape(itineraire)
        )
      ) %>%
      select(camion_lbl, clients, charge, capacite, taux, remplissage_html, distance_km, itin_html, camion)

    datatable(
      t_disp,
      rownames = FALSE,
      escape = FALSE,
      selection = "single",
      class = "compact stripe hover row-border nowrap",
      options = list(
        pageLength = 10,
        lengthMenu = c(10, 20, 35),
        scrollX = TRUE,
        dom = "ftip",
        columnDefs = list(
          list(visible = FALSE, targets = c(4, 8)),
          list(orderData = 8, targets = 0),
          list(orderData = 4, targets = 5),
          list(className = "dt-right", targets = c(1, 2, 3, 6)),
          list(orderable = FALSE, targets = c(7))
        )
      ),
      colnames = c("Camion", "Villes", "Charge (t)", "Q (t)", "Taux_num", "Remplissage", "Distance (km)", "Itinéraire (aperçu)", "Cam_num")
    ) %>%
      formatRound("distance_km", 1, mark = " ")
  })

  output$selected_itin <- renderUI({
    t <- tours()
    sel_row <- input$tab_camions_rows_selected
    if (is.null(sel_row) || length(sel_row) == 0 || sel_row > nrow(t)) {
      return(NULL)
    }
    row <- t[sel_row, ]
    div(
      class = "itin-box",
      strong(sprintf("Camion %d — %d villes · %d / %d t (%s %%) · %s km",
                     row$camion, row$clients, row$charge, row$capacite, fmt(row$taux, 1), fmt(row$distance_km, 1))),
      tags$br(),
      span(paste("Casablanca →", row$itineraire, "→ Casablanca"))
    )
  })

  chart_h_tours <- reactive(max(340, min(580, nrow(tours()) * 21 + 100)))

  output$plot_charge_ui <- renderUI({
    plotlyOutput("plot_charge", height = chart_h_tours())
  })

  output$plot_truck_dist_ui <- renderUI({
    plotlyOutput("plot_truck_dist", height = chart_h_tours())
  })

  output$plot_charge <- renderPlotly({
    t <- tours() %>% arrange(desc(camion))
    cols <- setNames(cam_cols(nrow(t)), sort(t$camion))
    bar_cols <- unname(cols[as.character(t$camion)])
    lab <- paste("C", t$camion)
    plot_ly(
      y = lab, x = t$charge, type = "bar", orientation = "h",
      name = "Charge (t)", showlegend = FALSE,
      marker = list(color = bar_cols),
      text = paste0(t$charge, " t (", fmt(t$taux, 0), " %)"),
      hovertext = sprintf("Camion %d : %d / %d t (%s %%) — %d villes", t$camion, t$charge, t$capacite, fmt(t$taux, 1), t$clients),
      hoverinfo = "text", textposition = "inside", insidetextanchor = "middle"
    ) %>%
      add_trace(
        x = t$capacite - t$charge, name = "Libre (t)", showlegend = FALSE,
        marker = list(color = if (is_dark()) "rgba(148,163,184,0.22)" else "#E2E8F0"),
        hovertext = sprintf("Camion %d : %d t libres", t$camion, t$capacite - t$charge),
        text = "", textposition = "none", hoverinfo = "text"
      ) %>%
      plotly_theme(is_dark(), margin = list(t = 12, r = 16, b = 45, l = 48)) %>%
      layout(
        barmode = "stack",
        xaxis = list(title = "tonnes", range = c(0, max(t$capacite) * 1.02)),
        yaxis = list(title = "", categoryorder = "array", categoryarray = lab)
      )
  })

  output$plot_truck_dist <- renderPlotly({
    t <- tours()
    cols <- setNames(cam_cols(nrow(t)), sort(t$camion))
    if (nrow(t) > 10) {
      t_ord <- t %>% arrange(desc(camion))
      lab <- paste("C", t_ord$camion)
      xmax <- max(t_ord$distance_km) * 1.22
      plot_ly(
        y = lab, x = t_ord$distance_km, type = "bar", orientation = "h",
        showlegend = FALSE,
        marker = list(color = unname(cols[as.character(t_ord$camion)])),
        text = paste(fmt(t_ord$distance_km, 0), "km"),
        textposition = "outside", cliponaxis = FALSE,
        hovertext = sprintf("Camion %d : %s km (%d villes, %d t)", t_ord$camion, fmt(t_ord$distance_km, 1), t_ord$clients, t_ord$charge),
        hoverinfo = "text"
      ) %>%
        plotly_theme(is_dark(), margin = list(t = 12, r = 24, b = 45, l = 48)) %>%
        layout(
          xaxis = list(title = "Distance (km)", range = c(0, xmax)),
          yaxis = list(title = "", categoryorder = "array", categoryarray = lab)
        )
    } else {
      lab <- paste("C", t$camion)
      ymax <- max(t$distance_km) * 1.20
      plot_ly(
        x = lab, y = t$distance_km, type = "bar",
        showlegend = FALSE,
        marker = list(color = unname(cols[as.character(t$camion)])),
        text = paste(fmt(t$distance_km, 0), "km"),
        textposition = "outside", cliponaxis = FALSE,
        hovertext = sprintf("Camion %d : %s km (%d villes, %d t)", t$camion, fmt(t$distance_km, 1), t$clients, t$charge),
        hoverinfo = "text"
      ) %>%
        plotly_theme(is_dark(), margin = list(t = 22, r = 16, b = 45, l = 55)) %>%
        layout(
          xaxis = list(title = "Camion", categoryorder = "array", categoryarray = lab),
          yaxis = list(title = "Distance (km)", range = c(0, ymax))
        )
    }
  })

  # ---- onglet Comparer
  cmp_data <- function(m) {
    req(m, m %in% methodes(), input$capacite)
    cap <- as.integer(input$capacite)
    d <- routes %>% filter(jeu == input$jeu, capacite == cap, methode == m)
    req(nrow(d) > 0)
    d
  }

  cmp_bounds <- reactive({
    if (!isTRUE(input$cmp_sync)) return(NULL)
    da <- cmp_data(input$cmp_a)
    db <- cmp_data(input$cmp_b)
    bind_rows(da %>% select(lat, lon), db %>% select(lat, lon))
  })

  output$hdr_a <- renderUI({
    req(input$cmp_a %in% methodes())
    r <- res_j() %>% filter(methode == input$cmp_a)
    span(sprintf("A · %s — %s km · %d camions", r$methode, fmt(r$distance_km, 1), r$camions))
  })
  output$hdr_b <- renderUI({
    req(input$cmp_b %in% methodes())
    r <- res_j() %>% filter(methode == input$cmp_b)
    span(sprintf("B · %s — %s km · %d camions", r$methode, fmt(r$distance_km, 1), r$camions))
  })

  output$map_a <- renderLeaflet({
    da <- cmp_data(input$cmp_a)
    make_map(da, tours_of(da, input$jeu), input$jeu, "Tous", input$real, input$fond, FALSE, is_dark(), cmp_bounds())
  })
  output$map_b <- renderLeaflet({
    db <- cmp_data(input$cmp_b)
    make_map(db, tours_of(db, input$jeu), input$jeu, "Tous", input$real, input$fond, FALSE, is_dark(), cmp_bounds())
  })

  output$cmp_diff <- renderUI({
    req(input$cmp_a %in% methodes(), input$cmp_b %in% methodes())
    ra <- res_j() %>% filter(methode == input$cmp_a)
    rb <- res_j() %>% filter(methode == input$cmp_b)
    ecart <- rb$distance_km - ra$distance_km
    pct <- ecart / ra$distance_km * 100
    cls <- if (abs(ecart) < 0.05) "equal" else if (ecart < 0) "better" else "worse"
    txt <- if (abs(ecart) < 0.05) {
      "Les deux méthodes obtiennent la même distance totale."
    } else {
      sprintf(
        "B (%s) parcourt %s km de %s que A (%s), soit %s %%.",
        rb$methode, fmt(abs(ecart), 1), if (ecart > 0) "plus" else "moins",
        ra$methode, fmt(abs(pct), 1)
      )
    }
    div(class = paste("cmp-banner", cls), txt)
  })

  output$tab_cmp <- renderDT({
    req(input$cmp_a %in% methodes(), input$cmp_b %in% methodes())
    ra <- res_j() %>% filter(methode == input$cmp_a)
    rb <- res_j() %>% filter(methode == input$cmp_b)
    df <- data.frame(
      Indicateur = c("Distance totale (km)", "Camions utilisés", "Remplissage moyen (%)", "Temps de calcul (s)"),
      A = c(fmt(ra$distance_km, 1), fmt(ra$camions), fmt(ra$taux_remplissage, 1), fmt(ra$temps_s, 4)),
      B = c(fmt(rb$distance_km, 1), fmt(rb$camions), fmt(rb$taux_remplissage, 1), fmt(rb$temps_s, 4)),
      Diff = c(
        sprintf("%s km (%s %%)", fmt(rb$distance_km - ra$distance_km, 1), fmt((rb$distance_km / ra$distance_km - 1) * 100, 1)),
        sprintf("%+d", rb$camions - ra$camions),
        sprintf("%s pts", fmt(rb$taux_remplissage - ra$taux_remplissage, 1)),
        sprintf("%s s", fmt(rb$temps_s - ra$temps_s, 4))
      ),
      stringsAsFactors = FALSE
    )
    datatable(
      df, rownames = FALSE, options = list(dom = "t"),
      colnames = c("Indicateur", paste("A :", ra$methode), paste("B :", rb$methode), "Écart (B - A)")
    )
  })

  # ---- onglet Scénarios (Q)
  sc_plot <- function(ycol, ytitle) {
    df <- res_j_all()
    ms <- order_methods(df$methode)
    p <- plot_ly()
    for (m in ms) {
      sub <- df %>% filter(methode == m) %>% arrange(capacite)
      col <- unname(METH_COLORS[m])
      if (is.na(col)) col <- BLEU
      p <- p %>% add_trace(
        x = sub$capacite, y = sub[[ycol]], type = "scatter", mode = "lines+markers",
        name = m, line = list(color = col, width = 2.6), marker = list(color = col, size = 8),
        hovertemplate = paste0("<b>", m, "</b><br>Q = %{x} t<br>", ytitle, " : %{y}<extra></extra>")
      )
    }
    p %>%
      plotly_theme(is_dark(), margin = list(t = 20, r = 20, b = 55, l = 60)) %>%
      layout(
        xaxis = list(title = "Capacité des camions Q (t)"),
        yaxis = list(title = ytitle),
        legend = list(orientation = "h", y = -0.22)
      )
  }

  output$plot_sc_dist   <- renderPlotly(sc_plot("distance_km", "Distance totale (km)"))
  output$plot_sc_trucks <- renderPlotly(sc_plot("camions", "Camions"))
  output$plot_sc_fill   <- renderPlotly(sc_plot("taux_remplissage", "Remplissage moyen (%)"))

  output$tab_sc <- renderDT({
    df <- res_j_all() %>%
      arrange(capacite, distance_km) %>%
      select(capacite, methode, camions, distance_km, taux_remplissage, temps_s)
    datatable(
      df, rownames = FALSE,
      options = list(pageLength = 15, dom = "tip", scrollX = TRUE),
      colnames = c("Q (t)", "Méthode", "Camions", "Distance (km)", "Remplissage (%)", "Temps (s)")
    ) %>%
      formatRound("distance_km", 1, mark = " ") %>%
      formatRound("temps_s", 4) %>%
      formatStyle(
        "taux_remplissage",
        background = styleColorBar(c(0, 100), "rgba(5, 150, 105, 0.30)"),
        backgroundSize = "100% 78%", backgroundRepeat = "no-repeat", backgroundPosition = "center"
      )
  })

  # ---- onglet Résultats
  output$plot_dist <- renderPlotly({
    r <- res_j()
    best <- min(r$distance_km)
    cols <- unname(METH_COLORS[r$methode])
    cols[is.na(cols)] <- "#64748B"
    cols[r$distance_km == best] <- "#059669"
    gap <- (r$distance_km / best - 1) * 100
    lbl <- ifelse(abs(gap) < 0.05,
                  paste0(fmt(r$distance_km, 1), " km\n(★)"),
                  paste0(fmt(r$distance_km, 1), " km\n(+", fmt(gap, 1), " %)"))
    plot_ly(
      x = r$methode, y = r$distance_km, type = "bar",
      marker = list(color = cols),
      text = lbl, textposition = "outside", cliponaxis = FALSE,
      hovertext = sprintf("<b>%s</b><br>%s km · %d camions<br>Écart vs meilleure : +%s %%", r$methode, fmt(r$distance_km, 1), r$camions, fmt(gap, 1)),
      hoverinfo = "text"
    ) %>%
      plotly_theme(is_dark(), margin = list(t = 28, r = 18, b = 70, l = 60)) %>%
      layout(
        xaxis = list(title = "", categoryorder = "array", categoryarray = r$methode, tickangle = -18),
        yaxis = list(title = "km", range = c(0, max(r$distance_km) * 1.24))
      )
  })

  output$plot_temps <- renderPlotly({
    r <- res_j()
    tps <- pmax(r$temps_s, 1e-4)
    cols <- unname(METH_COLORS[r$methode])
    cols[is.na(cols)] <- "#64748B"
    plot_ly(
      x = r$methode, y = tps, type = "bar",
      marker = list(color = cols),
      text = paste(fmt(r$temps_s, 4), "s"), textposition = "outside", cliponaxis = FALSE,
      hoverinfo = "text"
    ) %>%
      plotly_theme(is_dark(), margin = list(t = 28, r = 18, b = 70, l = 60)) %>%
      layout(
        xaxis = list(title = "", categoryorder = "array", categoryarray = r$methode, tickangle = -18),
        yaxis = list(title = "s (échelle log)", type = "log")
      )
  })

  output$plot_pareto <- renderPlotly({
    r <- res_j()
    tps <- pmax(r$temps_s, 1e-4)
    cols <- unname(METH_COLORS[r$methode])
    cols[is.na(cols)] <- BLEU
    plot_ly(
      x = tps, y = r$distance_km, type = "scatter", mode = "markers+text",
      text = r$methode, textposition = "top center",
      marker = list(size = 15, color = cols, line = list(color = "white", width = 1.5)),
      hovertext = sprintf("<b>%s</b><br>Distance : %s km<br>Temps : %s s<br>Camions : %d", r$methode, fmt(r$distance_km, 1), fmt(r$temps_s, 4), r$camions),
      hoverinfo = "text"
    ) %>%
      plotly_theme(is_dark(), margin = list(t = 26, r = 35, b = 50, l = 65)) %>%
      layout(
        xaxis = list(title = "Temps de calcul (s, échelle log — plus à gauche = plus rapide)", type = "log"),
        yaxis = list(title = "Distance totale (km — plus bas = meilleur)")
      )
  })

  output$tab_res <- renderDT({
    r <- res_j() %>%
      mutate(ecart = round((distance_km / min(distance_km) - 1) * 100, 1)) %>%
      select(methode, camions, distance_km, ecart, temps_s, taux_remplissage)
    datatable(
      r, rownames = FALSE, options = list(dom = "t", scrollX = TRUE),
      colnames = c("Méthode", "Camions", "Distance (km)", "Écart vs meilleure (%)", "Temps (s)", "Remplissage (%)")
    ) %>%
      formatRound("distance_km", 1, mark = " ") %>%
      formatRound("temps_s", 4) %>%
      formatStyle("distance_km", fontWeight = styleEqual(min(r$distance_km), "bold")) %>%
      formatStyle(
        "taux_remplissage",
        background = styleColorBar(c(0, 100), "rgba(47, 85, 151, 0.32)"),
        backgroundSize = "100% 78%", backgroundRepeat = "no-repeat", backgroundPosition = "center"
      )
  })

  # ---- onglet Données
  cur_cust <- reactive({
    cust[[input$jeu]] %>% filter(code != "DEP")
  })

  output$data_kpis <- renderUI({
    cc <- cur_cust()
    layout_columns(
      col_widths = c(3, 3, 3, 3), fill = FALSE,
      value_box("Villes clientes", fmt(nrow(cc)), p("hors dépôt Casablanca"), theme = "primary"),
      value_box("Demande totale", paste(fmt(sum(cc$demande)), "t"), p("toutes villes cumulées"), theme = "secondary"),
      value_box("Demande moyenne", paste(fmt(mean(cc$demande), 1), "t"), p(sprintf("de %d à %d t", min(cc$demande), max(cc$demande))), theme = "primary"),
      value_box("Population cumulée", fmt(sum(as.numeric(cc$population))), p("source GeoNames"), theme = "secondary")
    )
  })

  output$plot_dem_hist <- renderPlotly({
    cc <- cur_cust()
    cnt <- cc %>% count(demande)
    plot_ly(
      x = factor(cnt$demande), y = cnt$n, type = "bar",
      marker = list(color = BLEU),
      text = cnt$n, textposition = "outside", cliponaxis = FALSE,
      hovertemplate = "Demande %{x} t : %{y} villes<extra></extra>"
    ) %>%
      plotly_theme(is_dark(), margin = list(t = 22, r = 16, b = 45, l = 48)) %>%
      layout(
        xaxis = list(title = "Demande (t)"),
        yaxis = list(title = "Nombre de villes", range = c(0, max(cnt$n) * 1.18))
      )
  })

  output$plot_top_cities <- renderPlotly({
    top <- cur_cust() %>% arrange(desc(population)) %>% head(15) %>% arrange(population)
    plot_ly(
      y = top$ville, x = top$population, type = "bar", orientation = "h",
      marker = list(color = "#0891B2"),
      hovertemplate = "<b>%{y}</b><br>Population : %{x:,}<extra></extra>"
    ) %>%
      plotly_theme(is_dark(), margin = list(t = 12, r = 20, b = 45, l = 110)) %>%
      layout(
        xaxis = list(title = "Population"),
        yaxis = list(title = "", categoryorder = "array", categoryarray = top$ville)
      )
  })

  output$tab_data <- renderDT({
    cc <- cur_cust() %>%
      select(ville, demande, population, lat, lon) %>%
      arrange(desc(demande), desc(population))
    datatable(
      cc, rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE),
      colnames = c("Ville", "Demande (t)", "Population", "Latitude", "Longitude")
    ) %>%
      formatStyle(
        "demande",
        background = styleColorBar(c(0, 10), "rgba(47, 85, 151, 0.35)"),
        backgroundSize = "100% 78%", backgroundRepeat = "no-repeat", backgroundPosition = "center"
      ) %>%
      formatRound("population", 0, mark = " ")
  })

  # ---- téléchargements
  output$dl <- downloadHandler(
    filename = function() {
      paste0("tournees_", input$jeu, "_Q", input$capacite, "_", gsub("[^A-Za-z0-9]+", "-", input$methode), ".csv")
    },
    content = function(file) {
      write.csv(
        sel() %>% select(camion, ordre, code, ville, lat, lon, demande, charge_camion, capacite),
        file, row.names = FALSE, fileEncoding = "UTF-8"
      )
    }
  )

  output$dl_res <- downloadHandler(
    filename = function() paste0("synthese_cvrp_", Sys.Date(), ".csv"),
    content = function(file) write.csv(results, file, row.names = FALSE, fileEncoding = "UTF-8")
  )
}

shinyApp(ui, server)
