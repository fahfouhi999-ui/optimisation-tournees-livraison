# install.packages(c("shiny", "leaflet", "dplyr", "ggplot2", "DT"))
library(shiny); library(leaflet); library(dplyr); library(ggplot2); library(DT)

routes  <- read.csv("routes.csv",  stringsAsFactors = FALSE, encoding = "UTF-8")
results <- read.csv("results.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
geo <- if (file.exists("geometry.csv")) read.csv("geometry.csv", stringsAsFactors = FALSE) else
  data.frame(key = character(), pts = character())

# forme réelle d'une tournée (fournie par fetch_road_geometry.py), sinon NULL
get_line <- function(key) {
  p <- geo$pts[geo$key == key]
  if (length(p) == 0 || is.na(p[1]) || p[1] == "") return(NULL)
  xy <- do.call(rbind, strsplit(strsplit(p[1], ";")[[1]], ","))
  data.frame(lon = as.numeric(xy[, 1]), lat = as.numeric(xy[, 2]))
}

ui <- fluidPage(
  titlePanel("Tournées de livraison (CVRP) : exact vs plus proche voisin"),
  sidebarLayout(
    sidebarPanel(
      selectInput("jeu", "Jeu de données", c("petit", "grand")),
      uiOutput("methode_ui"),
      uiOutput("camion_ui"),
      checkboxInput("real", "Routes réelles (si geometry.csv existe)", TRUE),
      checkboxInput("labels", "Afficher les noms", TRUE),
      hr(), h4("Résumé des méthodes"), tableOutput("tab")
    ),
    mainPanel(tabsetPanel(
      tabPanel("Carte", leafletOutput("map", height = 620)),
      tabPanel("Détail des camions", DTOutput("camions")),
      tabPanel("Comparaison", plotOutput("bar", height = 300), plotOutput("temps", height = 300))
    ))
  )
)

server <- function(input, output, session) {
  res_jeu <- reactive(results %>% filter(jeu == input$jeu))
  output$methode_ui <- renderUI(selectInput("methode", "Méthode", unique(res_jeu()$methode)))

  sel <- reactive({
    req(input$methode, input$methode %in% res_jeu()$methode)
    d <- routes %>% filter(jeu == input$jeu, methode == input$methode)
    req(nrow(d) > 0); d
  })

  output$camion_ui <- renderUI(selectInput("camion", "Camion", c("Tous", sort(unique(sel()$camion)))))

  output$map <- renderLeaflet({
    d <- sel(); req(input$camion)
    if (input$camion != "Tous") d <- d %>% filter(camion == as.integer(input$camion))
    cam <- sort(unique(routes$camion))
    pal <- colorFactor(hcl.colors(max(length(cam), 3), "Dark 3")[seq_along(cam)], domain = cam)
    m <- leaflet() %>% addTiles()
    for (k in sort(unique(d$camion))) {
      dk <- d %>% filter(camion == k) %>% arrange(ordre)
      ln <- if (input$real) get_line(paste(input$jeu, input$methode, dk$capacite[1], k, sep = "|")) else NULL
      if (is.null(ln)) ln <- data.frame(lon = dk$lon, lat = dk$lat)     # sinon ligne droite
      m <- m %>% addPolylines(lng = ln$lon, lat = ln$lat, color = pal(k), weight = 3, opacity = 0.8)
    }
    cl <- d %>% filter(code != "DEP") %>% distinct(code, .keep_all = TRUE)
    m <- m %>% addCircleMarkers(data = cl, lng = ~lon, lat = ~lat, radius = 5, color = ~pal(camion), fillOpacity = 0.9,
                                label = if (input$labels) ~paste0(ville, " (demande ", demande, " t)") else NULL)
    dep <- d %>% filter(code == "DEP") %>% slice(1)
    m %>% addMarkers(lng = dep$lon, lat = dep$lat, label = "Dépôt : Casablanca")
  })

  output$camions <- renderDT({
    sel() %>% filter(code != "DEP") %>% group_by(camion) %>%
      summarise(clients = n(), charge_t = first(charge_camion), itineraire = paste(ville, collapse = " → "), .groups = "drop") %>%
      datatable(options = list(pageLength = 15), rownames = FALSE)
  })

  output$tab <- renderTable(res_jeu() %>% select(methode, camions, distance_km, temps_s))

  output$bar <- renderPlot(
    ggplot(res_jeu(), aes(methode, distance_km, fill = methode)) + geom_col() +
      geom_text(aes(label = distance_km), vjust = -0.3) +
      labs(title = "Distance totale (km)", x = NULL, y = "km") + theme_minimal() + theme(legend.position = "none"))
  output$temps <- renderPlot(
    ggplot(res_jeu(), aes(methode, temps_s, fill = methode)) + geom_col() +
      labs(title = "Temps de calcul (s)", x = NULL, y = "s") + theme_minimal() + theme(legend.position = "none"))
}
shinyApp(ui, server)
