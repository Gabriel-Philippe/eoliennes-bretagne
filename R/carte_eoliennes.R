# =============================================================================
# Carte des éoliennes terrestres en Bretagne (mâts et état des parcs)
# Produit une page web interactive (Leaflet) : docs/index.html
# Lancer : ouvrir ce fichier dans RStudio puis « Source » (Ctrl+Maj+S)
# =============================================================================

library(sf)          # données spatiales (lecture, projection, géométries)
library(dplyr)       # manipulation de tableaux
library(leaflet)     # carte web interactive
library(htmlwidgets) # enregistrement de la carte en page HTML

# Se placer à la racine du projet (dossier parent de R/)
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  setwd(dirname(dirname(rstudioapi::getSourceEditorContext()$path)))
}

# -----------------------------------------------------------------------------
# 1. Télécharger les données
# -----------------------------------------------------------------------------
dir.create("data", showWarnings = FALSE)

# 1a. Flux WFS de la DREAL Bretagne sur GéoBretagne (données Géorisques)
#     On demande les données dans leur projection d'origine (Lambert 93)
wfs <- function(couche) {
  paste0("https://geobretagne.fr/geoserver/eolien_bretagne/wfs?service=WFS",
         "&version=2.0.0&request=GetFeature&outputFormat=application/json",
         "&typeNames=eolien_bretagne:", couche)
}
download.file(wfs("aerogenerateurs_georisques_vgs"), "data/mats.geojson", mode = "wb")
download.file(wfs("parcs_eoliens_georisques_vgs"),    "data/parcs.geojson", mode = "wb")

# 1b. Contours des communes de Bretagne (API Découpage administratif, d'après Admin Express IGN)
download.file(paste0("https://geo.api.gouv.fr/communes?codeRegion=53&format=geojson",
                     "&geometry=contour&fields=code,nom,codeDepartement"),
              "data/communes_bretagne.geojson", mode = "wb")

# -----------------------------------------------------------------------------
# 2. Lire et préparer les données
# -----------------------------------------------------------------------------
mats  <- st_read("data/mats.geojson",  quiet = TRUE) |> st_set_crs(2154)
parcs <- st_read("data/parcs.geojson", quiet = TRUE) |> st_drop_geometry() |>
  arrange(desc(date_maj)) |>
  distinct(id_parc, .keep_all = TRUE)   # certains parcs sont en double : on garde la fiche la plus récente

communes <- st_read("data/communes_bretagne.geojson", quiet = TRUE) |>
  st_transform(2154) |>                                 # Lambert 93 : on travaille en mètres
  st_simplify(dTolerance = 80, preserveTopology = TRUE) # alléger la page web

# On ajoute aux mâts le nom du parc et ses dates (jointure attributaire)
mats <- mats |>
  left_join(select(parcs, id_parc, nom_usuel, date_delivrance_autorisation,
                   date_mise_en_service), by = "id_parc") |>
  mutate(
    puissance_mw = as.numeric(puissance_mw),
    hauteur_totale = as.numeric(hauteur_totale),
    diametre_rotor = as.numeric(diametre_rotor),
    etat = ifelse(is.na(etat_parc) | etat_parc == "", "Non renseigné", etat_parc),
    annee_service = substr(date_mise_en_service, 1, 4)
  )

# Contrôle qualité : chaque mât doit tomber dans sa commune (code INSEE), à 1 km près
centres_communes <- communes |> select(code) |> st_point_on_surface()
commune_du_mat <- communes[match(mats$code_insee, communes$code), ]
connue <- !is.na(commune_du_mat$code)       # code INSEE présent dans la liste actuelle
bien_place <- rep(TRUE, nrow(mats))
bien_place[connue] <- as.numeric(st_distance(mats[connue, ], commune_du_mat[connue, ],
                                             by_element = TRUE)) <= 1000
mats$position_approx <- !bien_place

message(sum(!bien_place), " mât(s) mal localisé(s) dans la source : replacés dans leur commune (position approximative)")
print(st_drop_geometry(mats[!bien_place, c("id_aerogenerateur", "nom_commune")]))

# Les mâts mal placés sont replacés au centre de leur commune, alignés tous les 300 m
a_replacer <- which(!bien_place)
if (length(a_replacer) > 0) {
  centre <- st_coordinates(centres_communes[match(mats$code_insee[a_replacer], centres_communes$code), ])
  rang <- ave(a_replacer, mats$code_insee[a_replacer], FUN = seq_along)
  nouvelles <- st_sfc(lapply(seq_along(a_replacer), function(i)
    st_point(c(centre[i, 1] + (rang[i] - 1) * 300, centre[i, 2]))), crs = 2154)
  st_geometry(mats)[a_replacer] <- nouvelles
}

# Regroupement des mâts par parc : un point au centre du parc, puissance totale
parcs_pts <- mats |>
  group_by(id_parc) |>
  summarise(nom = first(ifelse(is.na(nom_usuel) | nom_usuel == "", nom_commune, nom_usuel)),
            commune = first(nom_commune),
            etat = first(etat),
            nb_mats = n(),
            puissance_mw = sum(puissance_mw, na.rm = TRUE),
            approx = any(position_approx),
            do_union = TRUE) |>
  st_centroid()

# Puissance en exploitation par commune
puissance_communes <- mats |>
  st_drop_geometry() |>
  filter(etat == "En exploitation") |>
  group_by(code_insee) |>
  summarise(nb_mats = n(), puissance_mw = sum(puissance_mw, na.rm = TRUE))

communes_eol <- communes |>
  inner_join(puissance_communes, by = c("code" = "code_insee"))

departements <- communes |> group_by(codeDepartement) |> summarise()

# Leaflet travaille en WGS84 (coordonnées GPS)
mats         <- st_transform(mats, 4326)
parcs_pts    <- st_transform(parcs_pts, 4326)
communes_eol <- st_transform(communes_eol, 4326)
departements <- st_transform(departements, 4326)

# -----------------------------------------------------------------------------
# 3. La carte
# -----------------------------------------------------------------------------
etats <- c("En exploitation", "En construction", "En attente de construction",
           "En instruction", "En démantèlement", "Non renseigné")
couleurs <- c("#1a1a1a", "#1a1a1a", "#2f6fd6", "#2e9e4f", "#8c8c8c", "#d62728")
# « En construction » : même noir que « En exploitation », avec un contour jaune
# « Non renseigné » : cercle vide (blanc) avec un contour noir
remplissage <- setNames(couleurs, etats); remplissage["Non renseigné"] <- "#ffffff"
contour_construction <- "#f2c200"
couleur_approx <- "#d62728"   # contour des mâts à position approximative
pal_etat <- colorFactor(couleurs, levels = etats)

pal_com <- colorBin(c("#fdb863", "#f98e2b", "#e3620f", "#b04a07", "#7a3105"), domain = communes_eol$puissance_mw,
                    bins = c(0, 10, 20, 40, 80, Inf))

compte <- table(factor(mats$etat, levels = etats))
# Puissance des parcs construits (en exploitation) : Bretagne et départements
noms_dep <- c("22" = "Côtes-d'Armor", "29" = "Finistère", "35" = "Ille-et-Vilaine", "56" = "Morbihan")
mw <- function(x) paste(format(round(x), big.mark = " "), "MW")   # 1 512 MW
exploit <- st_drop_geometry(mats) |> filter(etat == "En exploitation")
puissance_dep <- exploit |>
  group_by(code_dept) |>
  summarise(puissance_mw = sum(puissance_mw, na.rm = TRUE)) |>
  arrange(desc(puissance_mw))
lignes_dep <- paste0(sprintf("<div><span>%s</span><b>%s</b></div>",
                             noms_dep[puissance_dep$code_dept], mw(puissance_dep$puissance_mw)),
                     collapse = "")

titre <- sprintf(
  "<h1>Éoliennes terrestres en Bretagne</h1>
   <div class='chiffres'>
     <div><b>%d</b><span>en exploitation</span></div>
     <div><b>%d</b><span>en construction</span></div>
     <div><b>%d</b><span>en attente de construction</span></div>
     <div><b>%d</b><span>en instruction</span></div>
   </div>
   <div class='bloc-puissance'>
     <p class='total'>Puissance des parcs éoliens en Bretagne : <b>%s</b></p>
     <p class='precision'>parcs construits, en exploitation</p>
     <div class='departements'>%s</div>
   </div>
   <p class='source'>Source : DREAL Bretagne / Géorisques (GéoBretagne), %s</p>",
  compte[["En exploitation"]], compte[["En construction"]],
  compte[["En attente de construction"]], compte[["En instruction"]],
  mw(sum(exploit$puissance_mw, na.rm = TRUE)), lignes_dep,
  format(Sys.Date(), "%m/%Y"))

popup_mat <- with(mats, sprintf(
  "<b>%s</b> · %s<br>%s<br><b>%s</b><br>
   %.1f MW · hauteur %s m · rotor %s m<br>%s %s<br>
   Balisage : %s (%s)<br>Mise en service : %s%s",
  ifelse(is.na(nom_usuel), id_parc, nom_usuel), nom_eolienne, nom_commune, etat,
  puissance_mw, hauteur_totale, diametre_rotor, constructeur, reference_modele,
  type_feu, periode_allumage, ifelse(is.na(annee_service) | annee_service == "", "–", annee_service),
  ifelse(position_approx, "<br><i>⚠ Coordonnées erronées dans la source : position approximative (centre de la commune)</i>", "")))

plan_ign <- paste0(
  "https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0",
  "&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&TILEMATRIXSET=PM",
  "&FORMAT=image/png&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}")
ortho_ign <- paste0(
  "https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0",
  "&LAYER=ORTHOIMAGERY.ORTHOPHOTOS&STYLE=normal&TILEMATRIXSET=PM",
  "&FORMAT=image/jpeg&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}")
fonds <- c("OpenStreetMap", "Fond gris neutre (Esri)", "Plan IGN", "Photos aériennes IGN")

# Noms des couches = légende : pastille de couleur + libellé + nombre de mâts
etats_presents <- etats[etats %in% mats$etat]
couche_etat <- setNames(
  sprintf('<span class="pastille" style="background:%s;box-shadow:0 0 0 %s %s"></span>%s <span class="nb">(%d)</span>',
          remplissage[etats_presents],
          ifelse(etats_presents %in% c("En construction", "Non renseigné"), "2px", "1px"),
          ifelse(etats_presents == "En construction", contour_construction,
                 ifelse(etats_presents == "Non renseigné", "#1a1a1a", "#999")),
          etats_presents, compte[etats_presents]),
  etats_presents)

classes <- c("moins de 10", "10 à 20", "20 à 40", "40 à 80", "80 et plus")
couche_communes <- paste0(
  "En exploitation, par commune (MW)<div class='degrade'>",
  paste0(sprintf("<span><i style='background:%s'></i>%s</span>",
                 pal_com(c(5, 15, 30, 60, 100)), classes), collapse = ""),
  "</div>")
couche_noms <- "Nom et puissance des parcs <span class='nb'>(regroupés selon le zoom)</span>"

style_legende <- htmltools::tags$style(htmltools::HTML("
  .leaflet-container { font-family: 'Segoe UI', system-ui, -apple-system, Roboto, sans-serif; }

  /* Panneaux (titre, légende, fonds) : cartes blanches à coins arrondis */
  .panneau, .leaflet-control-layers {
    background: rgba(255,255,255,.96) !important; border: none !important; border-radius: 10px !important;
    box-shadow: 0 2px 14px rgba(20,30,45,.18) !important; color: #1b2230; }
  .panneau { padding: 12px 16px 10px; max-width: 330px; }
  .panneau h1 { font-size: 15px; font-weight: 700; margin: 0 0 9px; letter-spacing: -.2px;
                padding-bottom: 7px; border-bottom: 2px solid #1b2230; }
  .bloc-puissance { margin-top: 10px; padding-top: 8px; border-top: 1px solid #1b2230; }
  .bloc-puissance .total { margin: 0; font-size: 12.5px; }
  .bloc-puissance .total b { font-size: 14px; }
  .bloc-puissance .precision { margin: 0 0 5px; font-size: 10.5px; color: #8a93a1; }
  .departements div { display: flex; justify-content: space-between; gap: 16px; font-size: 12px; line-height: 1.6; }
  .departements b { font-weight: 600; font-variant-numeric: tabular-nums; }
  .chiffres { display: grid; grid-template-columns: 1fr 1fr; gap: 6px 14px; }
  .chiffres b { display: block; font-size: 18px; font-weight: 700; line-height: 1.1; }
  .chiffres span { font-size: 11px; color: #5b6473; }
  .panneau .source { margin: 8px 0 0; font-size: 10.5px; color: #8a93a1; }

  /* Légende = liste des couches */
  .leaflet-control-layers-expanded { padding: 10px 14px 10px 10px !important; font-size: 12.5px; line-height: 1.55; }
  .leaflet-control-layers label { display: flex; align-items: flex-start; margin: 1px 0; cursor: pointer; }
  .leaflet-control-layers label > span, .leaflet-control-layers label > div { display: flex; align-items: flex-start; }
  .leaflet-control-layers-selector { accent-color: #1b2230; margin: 3px 6px 0 2px !important; }
  .leaflet-control-layers-separator { display: none; }
  .section-legende { font-size: 10.5px; font-weight: 700; letter-spacing: .6px; text-transform: uppercase;
    color: #8a93a1; margin: 8px 0 3px 4px; }
  .section-legende:first-child { margin-top: 2px; }
  .note-legende { font-size: 11px; color: #5b6473; margin: 8px 0 0 4px; display: flex; align-items: center; }
  .pastille { display: inline-block; flex: none; width: 11px; height: 11px; border-radius: 50%;
              margin: 3px 7px 0 0; }
  .nb { color: #8a93a1; margin-left: 4px; }
  .degrade { margin: 4px 0 2px 1px; font-size: 11px; color: #5b6473; }
  .degrade span { display: flex; align-items: center; }
  .degrade i { display: inline-block; width: 16px; height: 10px; margin-right: 6px; border-radius: 2px; opacity: .85; }

  /* Éoliennes : léger relief */
  .leaflet-mats-pane path { filter: drop-shadow(0 1px 1.5px rgba(0,0,0,.35)); }

  /* Étiquettes et clusters */
  .leaflet-tooltip.etiquette-parc { background: rgba(255,255,255,.95); border: 1px solid #c9ced6;
    border-radius: 6px; box-shadow: 0 1px 4px rgba(20,30,45,.15); font-size: 10.5px; line-height: 1.25;
    text-align: center; padding: 3px 7px; color: #1b2230; white-space: nowrap; }
  .leaflet-tooltip.etiquette-parc::before { display: none; }
  .cluster-parcs div { background: rgba(255,255,255,.95); border: 1px solid #c9ced6; border-radius: 6px;
    box-shadow: 0 1px 4px rgba(20,30,45,.15); font-size: 10.5px; line-height: 1.25; text-align: center;
    padding: 3px 0; color: #1b2230; }
"))

carte <- leaflet(options = leafletOptions(zoomControl = FALSE, zoomSnap = 0.25, zoomDelta = 0.5)) |>   # boutons de zoom placés en bas à gauche
  # Ordre d'affichage : communes au fond, puis limites, puis éoliennes au-dessus
  addMapPane("communes", zIndex = 405) |>
  addMapPane("limites",  zIndex = 410) |>
  addMapPane("mats",     zIndex = 420) |>
  addTiles(group = "OpenStreetMap") |>
  addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Fond gris neutre (Esri)") |>
  addTiles(plan_ign, group = "Plan IGN", attribution = "© IGN – Géoplateforme") |>
  addTiles(ortho_ign, group = "Photos aériennes IGN", attribution = "© IGN – Géoplateforme") |>
  addPolygons(data = communes_eol, group = couche_communes,
              fillColor = ~pal_com(puissance_mw), fillOpacity = 0.6,
              color = "#fff", weight = 0.6, options = pathOptions(pane = "communes"),
              label = ~sprintf("%s : %.1f MW en exploitation (%d mâts)", nom, puissance_mw, nb_mats)) |>
  addPolylines(data = departements, color = "#5b6473", weight = 1.2,
               options = pathOptions(pane = "limites"))

# Une couche par état : on peut les afficher ou les masquer séparément
for (e in etats_presents) {
  sel <- mats$etat == e
  carte <- carte |>
    addCircleMarkers(data = mats[sel, ], group = couche_etat[[e]], radius = 4.5,
                     options = pathOptions(pane = "mats"),
                     color = ifelse(mats$position_approx[sel], couleur_approx,
                                    ifelse(e == "En construction", contour_construction,
                                           ifelse(e == "Non renseigné", "#1a1a1a", "#fff"))),
                     weight = ifelse(mats$position_approx[sel] | e %in% c("En construction", "Non renseigné"), 2, 1),
                     fillColor = remplissage[[e]], fillOpacity = 0.95,
                     popup = popup_mat[sel])
}

# Étiquettes des parcs (nom et puissance) regroupées en clusters selon le zoom :
# de loin, une bulle par secteur (nombre de parcs et puissance totale) ;
# à partir du zoom 12, chaque parc a son étiquette
icone_cluster <- JS("
  function(cluster) {
    var mw = 0;
    cluster.getAllChildMarkers().forEach(function(m) {
      var t = m.getTooltip() ? m.getTooltip().getContent() : '';
      var v = /([0-9]+(,[0-9]+)?) MW$/.exec(t);
      if (v) mw += parseFloat(v[1].replace(',', '.'));
    });
    var n = cluster.getChildCount();
    return L.divIcon({
      html: '<div><b>' + n + ' parcs</b><br>' + Math.round(mw) + ' MW</div>',
      className: 'cluster-parcs', iconSize: L.point(58, 34)
    });
  }")

carte <- carte |>
  addLabelOnlyMarkers(data = parcs_pts, group = couche_noms,
                      label = ~lapply(sprintf("<b>%s</b><br>%s MW", nom,
                                              format(round(puissance_mw, 1), decimal.mark = ",")),
                                      htmltools::HTML),
                      labelOptions = labelOptions(noHide = TRUE, direction = "top", offset = c(0, -6),
                                                  textOnly = FALSE, className = "etiquette-parc"),
                      clusterOptions = markerClusterOptions(
                        disableClusteringAtZoom = 12, maxClusterRadius = 70,
                        showCoverageOnHover = FALSE, iconCreateFunction = icone_cluster))

# Deux contrôles séparés :
#  - en haut à droite, sous le titre : les fonds de carte, dans un bouton repliable
#  - en bas à droite : la légende des éoliennes, toujours ouverte, avec cases à cocher
carte <- carte |>
  addControl(titre, position = "topleft", className = "panneau") |>
  addLayersControl(overlayGroups = c(unname(couche_etat), couche_communes, couche_noms),
                   position = "bottomright",
                   options = layersControlOptions(collapsed = FALSE)) |>
  hideGroup(c(couche_communes, fonds[-1])) |>
  onRender(sprintf("
    function(el, x) {
      var carte = this, fonds = {};
      %s.forEach(function(g) { fonds[g] = carte.layerManager.getLayerGroup(g, true); });
      L.control.layers(fonds, null, {collapsed: true, position: 'topright'}).addTo(carte);
      L.control.zoom({position: 'bottomleft', zoomInTitle: 'Zoom avant', zoomOutTitle: 'Zoom arrière'}).addTo(carte);
      // Cadrage initial : la Bretagne, en laissant la place du panneau de titre à gauche
      var panneau = el.querySelector('.panneau');
      var legende = el.querySelector('.leaflet-bottom.leaflet-right .leaflet-control-layers');
      carte.fitBounds([[47.25, -5.15], [48.95, -1.0]], {
        paddingTopLeft:     [(panneau ? panneau.offsetWidth : 0) + 20, 10],
        paddingBottomRight: [(legende ? legende.offsetWidth * 0.6 : 0), 10]});

      // Intertitres et note dans la légende
      var liste = el.querySelector('.leaflet-bottom.leaflet-right .leaflet-control-layers-overlays');
      var lignes = liste.querySelectorAll('label');
      function titre(txt, avant) {
        var d = document.createElement('div'); d.className = 'section-legende'; d.textContent = txt;
        liste.insertBefore(d, avant);
      }
      titre('État des parcs', lignes[0]);
      titre('Puissance', lignes[lignes.length - 2]);
      titre('Étiquettes', lignes[lignes.length - 1]);
      var n = document.createElement('div'); n.className = 'note-legende';
      n.style.margin = '2px 0 0 26px';
      n.innerHTML = '<span class=\"pastille\" style=\"background:#fff;box-shadow:0 0 0 2px #d62728\"></span>' +
                    'contour rouge : position approximative';
      liste.insertBefore(n, lignes[lignes.length - 2].previousSibling);
    }", jsonlite::toJSON(fonds))) |>
  htmlwidgets::prependContent(style_legende)

# -----------------------------------------------------------------------------
# 4. Enregistrer la page web (publiée ensuite par GitHub Pages depuis docs/)
# -----------------------------------------------------------------------------
dir.create("docs", showWarnings = FALSE)
saveWidget(carte, file = file.path(getwd(), "docs/index.html"),
           selfcontained = FALSE, libdir = "lib",
           title = "Éoliennes terrestres en Bretagne")
message("Carte enregistrée : docs/index.html")
