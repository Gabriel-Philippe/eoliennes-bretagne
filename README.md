# Éoliennes terrestres en Bretagne

Carte interactive des éoliennes terrestres bretonnes : chaque mât à son emplacement, avec l'état de son parc (en exploitation, en construction, en attente de construction, en instruction).

👉 **[Voir la carte](https://gabriel-philippe.github.io/eoliennes-bretagne/)**

## Ce que montre la carte
- **Un panneau de synthèse** : nombre de mâts par état, puissance des parcs en exploitation en Bretagne et par département.
- **Chaque éolienne** à son emplacement, colorée selon l'état du parc. Une couche par état, à afficher ou masquer.
- **Fiche de chaque mât** au clic : parc, commune, puissance, hauteur totale, diamètre du rotor, constructeur et modèle, balisage lumineux, année de mise en service.
- **Nom et puissance de chaque parc** en étiquette, en zoomant.
- **Puissance en exploitation par commune** (MW), en couche optionnelle.
- Une légende des éoliennes toujours visible, qui sert aussi de liste des couches : chaque couche se coche ou se décoche.
- Quatre fonds dans un bouton séparé : OpenStreetMap, fond gris neutre (Esri), Plan IGN et photographies aériennes (flux WMTS de la Géoplateforme IGN).

## Données
| Donnée | Source |
|---|---|
| Éoliennes (mâts) et parcs éoliens | DREAL Bretagne, données publiées par Géorisques, flux WFS [GéoBretagne](https://geobretagne.fr) |
| Contours des communes | [API Découpage administratif](https://geo.api.gouv.fr) (d'après Admin Express, IGN) |

Les données sont téléchargées à chaque exécution du script : la carte se met à jour en le relançant.

## Méthode
1. Téléchargement des mâts et des parcs par **flux WFS**, en Lambert 93 (EPSG:2154).
2. **Jointure attributaire** des mâts avec les parcs (nom, dates), après suppression des parcs en double.
3. **Contrôle qualité** : chaque mât doit tomber dans sa commune (code INSEE), à 1 km près. Au 02/12/2026, 36 mâts sur 983 ont des coordonnées erronées dans la source : ils sont replacés au centre de leur commune, signalés par un contour rouge, et leur fiche précise que la position est approximative.
4. **Regroupement par parc** : point au centre des mâts, avec une étiquette donnant le nom du parc et sa puissance totale. De loin, les étiquettes sont regroupées en clusters (nombre de parcs et puissance totale du secteur).
5. Agrégation de la puissance en exploitation par commune.
6. Carte interactive avec Leaflet, publiée par GitHub Pages.

## Reproduire
Avec R (paquets `sf`, `dplyr`, `leaflet`, `htmlwidgets`) : ouvrir `R/carte_eoliennes.R` dans RStudio et lancer **Source**. La page est produite dans `docs/index.html`.

## Outils
R · sf · Leaflet · WFS / WMTS · données ouvertes (DREAL Bretagne, Géorisques, IGN)
Réalisé avec l'aide de Claude Code.
