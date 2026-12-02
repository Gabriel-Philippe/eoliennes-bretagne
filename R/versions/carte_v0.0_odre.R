# =============================================================================
# VERSION 0.0 (archivée) : première carte, à partir du registre national ODRÉ
# Parcs placés dans leur commune (pas de coordonnées des mâts), puissance par commune.
# Remplacée par R/carte_eoliennes.R (mâts DREAL Bretagne / Géorisques).
# Produit : docs/index_v0.0.html
# =============================================================================

library(sf)
library(dplyr)
library(readr)
library(leaflet)
library(htmlwidgets)

# Se placer à la racine du projet (deux niveaux au-dessus de R/versions/)
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  setwd(dirname(dirname(dirname(rstudioapi::getSourceEditorContext()$path))))
}

# 1. Télécharger les données ---------------------------------------------------
dir.create("data", showWarnings = FALSE)
url_odre <- paste0(
  "https://odre.opendatasoft.com/api/explore/v2.1/catalog/datasets/",
  "registre-national-installation-production-stockage-electricite-agrege/",
  "exports/csv?where=filiere%3D%22Eolien%22%20and%20region%3D%22Bretagne%22",
  "&delimiter=%3B"
)
download.file(url_odre, "data/registre_eolien_bretagne.csv", mode = "wb")
if (!file.exists("data/communes_bretagne.geojson")) {
  download.file(paste0("https://geo.api.gouv.fr/communes?codeRegion=53&format=geojson",
                       "&geometry=contour&fields=code,nom,codeDepartement"),
                "data/communes_bretagne.geojson", mode = "wb")
}

# 2. Préparer les parcs éoliens -------------------------------------------------
parcs <- read_delim("data/registre_eolien_bretagne.csv", delim = ";",
                    col_types = cols(.default = col_character())) |>
  mutate(across(c(puismaxinstallee, energieannuelleglissanteinjectee), as.numeric)) |>
  filter(technologie == "Terrestre",
         !is.na(codeinseecommuneimplantation)) |>
  transmute(
    nom        = nominstallation,
    code_insee = codeinseecommuneimplantation,
    commune    = commune,
    puissance_mw   = puismaxinstallee / 1000,
    production_gwh = energieannuelleglissanteinjectee / 1e6,
    annee      = as.integer(substr(datemiseenservice_date, 1, 4))
  )

# 3. Communes et agrégats -------------------------------------------------------
communes <- st_read("data/communes_bretagne.geojson", quiet = TRUE) |>
  st_transform(2154) |>
  st_simplify(dTolerance = 80, preserveTopology = TRUE)

stats_communes <- parcs |>
  group_by(code_insee) |>
  summarise(nb_parcs = n(),
            puissance_mw = sum(puissance_mw, na.rm = TRUE),
            production_gwh = sum(production_gwh, na.rm = TRUE))

communes <- communes |> left_join(stats_communes, by = c("code" = "code_insee"))
departements <- communes |> group_by(codeDepartement) |> summarise()

points_parcs <- communes |>
  select(code) |>
  st_point_on_surface() |>
  inner_join(parcs, by = c("code" = "code_insee"))

communes     <- st_transform(communes, 4326)
departements <- st_transform(departements, 4326)
points_parcs <- st_transform(points_parcs, 4326)

# 4. La carte -------------------------------------------------------------------
communes_eol <- filter(communes, !is.na(puissance_mw))
pal <- colorBin("YlGn", domain = communes_eol$puissance_mw,
                bins = c(0, 10, 20, 40, 80, Inf))

total_mw <- round(sum(parcs$puissance_mw, na.rm = TRUE))
titre <- sprintf(
  "<b>Parcs éoliens terrestres en Bretagne</b><br>%d parcs · %d MW installés<br>
   <small>Source : registre national des installations (ODRÉ), %s</small>",
  nrow(parcs), total_mw, format(Sys.Date(), "%m/%Y"))

plan_ign <- paste0(
  "https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0",
  "&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&TILEMATRIXSET=PM",
  "&FORMAT=image/png&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}")

carte <- leaflet() |>
  addTiles(plan_ign, group = "Plan IGN", attribution = "© IGN – Géoplateforme") |>
  addTiles(group = "OpenStreetMap") |>
  addPolygons(data = communes_eol, group = "Puissance par commune",
              fillColor = ~pal(puissance_mw), fillOpacity = 0.75,
              color = "#666", weight = 0.4,
              label = ~sprintf("%s : %.1f MW", nom, puissance_mw),
              popup = ~sprintf("<b>%s</b><br>%d parc(s)<br>%.1f MW<br>%.1f GWh/an injectés",
                               nom, nb_parcs, puissance_mw, production_gwh)) |>
  addPolylines(data = departements, color = "#333", weight = 1.5) |>
  addCircleMarkers(data = points_parcs, group = "Parcs",
                   radius = ~sqrt(puissance_mw) * 2.5,
                   color = "#1f6f5c", fillOpacity = 0.6, weight = 1,
                   popup = ~sprintf("<b>%s</b><br>%s<br>%.1f MW · mis en service en %s",
                                    nom, commune, puissance_mw, annee)) |>
  addLegend(colors = pal(c(5, 15, 30, 60, 100)),
            labels = c("moins de 10", "10 à 20", "20 à 40", "40 à 80", "80 et plus"),
            opacity = 0.75, title = "Puissance installée<br>par commune (MW)",
            position = "bottomright") |>
  addControl(titre, position = "topright") |>
  addLayersControl(baseGroups = c("Plan IGN", "OpenStreetMap"),
                   overlayGroups = c("Puissance par commune", "Parcs"),
                   options = layersControlOptions(collapsed = TRUE))

dir.create("docs", showWarnings = FALSE)
saveWidget(carte, file = file.path(getwd(), "docs/index_v0.0.html"),
           selfcontained = FALSE, libdir = "lib",
           title = "Parcs éoliens en Bretagne (v0.0)")
message("Carte enregistrée : docs/index_v0.0.html")
