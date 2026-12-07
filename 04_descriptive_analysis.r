# MODULE 04 : ANALYSE DESCRIPTIVE

library(tidyverse)
library(janitor)
library(ggplot2)

# Importer la base originale
surveillance <- read_csv(
  "data/synthetic/surveillance_rdc_2025.csv"
) %>%
  clean_names()

# Examiner les données
glimpse(surveillance)

# Vérifier les noms des colonnes
names(surveillance)

# Regrouper les cas par semaine et par maladie

weekly_cases <- surveillance %>%
  group_by(annee, semaine_epi, maladie) %>%
  summarise(
    total_cas_suspects = sum(
      cas_suspects, na.rm = TRUE
    ),
    total_cas_confirmes = sum(
      cas_confirmes, na.rm = TRUE
    ),
    total_deces = sum(
      deces, na.rm = TRUE
    ),
    .groups = "drop"
  )

# Afficher les résultats
print(weekly_cases)

# Courbe épidémique hebdomadaire

graph_weekly <- ggplot(
  weekly_cases,
  aes(
    x = semaine_epi,
    y = total_cas_suspects,
    color = maladie,
    group = maladie
  )
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  scale_x_continuous(
    breaks = seq(1, 52, by = 4)
  ) +
  labs(
    title = "Évolution hebdomadaire des cas suspects",
    subtitle = "Surveillance épidémiologique simulée – RDC, 2025",
    x = "Semaine épidémiologique",
    y = "Nombre de cas suspects",
    color = "Maladie"
  ) +
  theme_minimal()

# Afficher le graphique
print(graph_weekly)

# Enregistrer le graphique
ggsave(
  "outputs/figures/weekly_epidemic_curve.png",
  graph_weekly,
  width = 10,
  height = 6
)

# Nombre de cas par province et par maladie

cases_province <- surveillance %>%
  group_by(province, maladie) %>%
  summarise(
    total_cas = sum(cas_suspects, na.rm = TRUE),
    total_confirmes = sum(cas_confirmes, na.rm = TRUE),
    total_deces = sum(deces, na.rm = TRUE),
    .groups = "drop"
  )

print(cases_province)

#Identification des provinces plus touchées

ranking_provinces <- surveillance %>%
  group_by(province) %>%
  summarise(
    total_cas = sum(cas_suspects, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_cas))

print(ranking_provinces)

# Graphique compartif

graph_province <- ggplot(
  ranking_provinces,
  aes(
    x = reorder(province, total_cas),
    y = total_cas
  )
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Répartition des cas suspects par province",
    subtitle = "Données synthétiques – RDC, 2025",
    x = "Province",
    y = "Nombre de cas suspects"
  ) +
  theme_minimal()

print(graph_province)

ggsave(
  "outputs/figures/cases_by_province.png",
  graph_province,
  width = 10,
  height = 6
)
print(ranking_provinces)

# Analyse par zone de santé

cases_zone <- surveillance %>%
  group_by(province, zone_sante) %>%
  summarise(
    total_cas = sum(cas_suspects, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_cas))

print(cases_zone)


#  Afficher les dix zones ayant le plus grand nombre de cas 
 
top_10_zones <- cases_zone %>%
  slice_max(
    order_by = total_cas,
    n = 10
  )

print(top_10_zones)

# Construire une population unique par zone
population_zone <- surveillance %>%
  distinct(province, zone_sante, population)

# Calculer les indicateurs par province et maladie
indicators <- surveillance %>%
  group_by(province, maladie) %>%
  summarise(
    cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
    deces = sum(deces, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    population_zone %>%
      group_by(province) %>%
      summarise(
        population_totale = sum(population),
        .groups = "drop"
      ),
    by = "province"
  ) %>%
  mutate(
    incidence_pour_100000 =
      (cas_confirmes / population_totale) * 100000,
    
    mortalite_pour_100000 =
      (deces / population_totale) * 100000,
    
    letalite_pourcentage =
      if_else(
        cas_confirmes > 0,
        (deces / cas_confirmes) * 100,
        NA_real_
      )
  )

print(indicators)

print(indicators, n = Inf)

# Classer les résultats par incidence décroissante

classement_incidence <- indicators %>%
  arrange(desc(incidence_pour_100000)) %>%
  select(
    province,
    maladie,
    cas_confirmes,
    population_totale,
    incidence_pour_100000,
    mortalite_pour_100000,
    letalite_pourcentage
  )

print(classement_incidence, n = Inf)

# Identifier les létalités les plus élevées

classement_letalite <- indicators %>%
  arrange(desc(letalite_pourcentage))

print(classement_letalite, n = Inf)

classement_mortalite <- indicators %>%
  arrange(desc(mortalite_pour_100000)) %>%
  select(
    province,
    maladie,
    deces,
    population_totale,
    mortalite_pour_100000
  )

print(classement_mortalite, n = Inf)

# MODULE 05 : DETECTION DES SIGNAUX

# Calculer un seuil statistique par zone et maladie

epidemic_signals <- surveillance %>%
  group_by(province, zone_sante, maladie) %>%
  mutate(
    moyenne_cas = mean(cas_suspects, na.rm = TRUE),
    ecart_type = sd(cas_suspects, na.rm = TRUE),
    
    seuil_alerte = moyenne_cas + 2 * ecart_type,
    
    signal_detecte = cas_suspects > seuil_alerte
  ) %>%
  ungroup() %>%
  filter(signal_detecte == TRUE) %>%
  select(
    province,
    zone_sante,
    maladie,
    semaine_epi,
    cas_suspects,
    moyenne_cas,
    seuil_alerte
  ) %>%
  arrange(desc(cas_suspects))

print(epidemic_signals)

#Verifications de nombre total de signaux

nrow(epidemic_signals)

#Identifier les maladies concernées

epidemic_signals %>%
  count(maladie, sort = TRUE)

#Vérification des signaux  de cholera

epidemic_signals %>%
  filter(grepl("chol", maladie, ignore.case = TRUE)) %>%
  arrange(desc(cas_suspects))
epidemic_signals %>%
  group_by(maladie) %>%
  summarise(
    nombre_signaux = n(),
    total_cas = sum(cas_suspects),
    moyenne_cas = mean(cas_suspects)
  ) %>%
  arrange(desc(nombre_signaux))

# MODULE 06 : VISUALISATION DES SIGNAUX

# Préparer le tableau récapitulatif
resume_signaux <- epidemic_signals %>%
  group_by(maladie) %>%
  summarise(
    nombre_signaux = n(),
    total_cas = sum(cas_suspects),
    moyenne_cas = mean(cas_suspects),
    .groups = "drop"
  )

# Graphique du nombre de signaux par maladie
library(ggplot2)

ggplot(resume_signaux,
       aes(x = reorder(maladie, nombre_signaux),
           y = nombre_signaux,
           fill = maladie)) +
  
  geom_col() +
  
  geom_text(aes(label = nombre_signaux),
            vjust = -0.5,
            size = 5) +
  
  labs(
    title = "Nombre de signaux épidémiques par maladie",
    subtitle = "Analyse de la surveillance épidémiologique en RDC",
    x = "Maladie",
    y = "Nombre de signaux",
    fill = "Maladie"
  ) +
  
  theme_minimal()

# MODULE 07 : ANALYSE DES SIGNAUX PAR PROVINCE

signaux_province <- epidemic_signals %>%
  group_by(province) %>%
  summarise(
    nombre_signaux = n(),
    total_cas = sum(cas_suspects),
    .groups = "drop"
  ) %>%
  arrange(desc(nombre_signaux))

# Afficher le tableau
print(signaux_province)

# Visualisation géographique par province
ggplot(signaux_province,
       aes(x = reorder(province, nombre_signaux),
           y = nombre_signaux)) +
  
  geom_col(fill = "steelblue") +
  
  geom_text(aes(label = nombre_signaux),
            hjust = -0.2,
            size = 4) +
  
  coord_flip() +
  
  labs(
    title = "Répartition des signaux épidémiques par province",
    subtitle = "Surveillance épidémiologique en RDC",
    x = "Province",
    y = "Nombre de signaux"
  ) +
  
  theme_minimal()

# Vérification du nombre de signaux

nrow(epidemic_signals)

# Vérification du total par province
signaux_province %>%
  summarise(
    total_signaux = sum(nombre_signaux)
  )

# Afficher toutes les provinces
print(signaux_province, n = Inf)

# Installation de package

install.packages("pak")
pak::pak("Peretsnkoji/rdcGeoR")

#Charger le package

library(rdcGeoR)
library(dplyr)
library(ggplot2)

install.packages("devtools")
devtools::install_github("Peretsnkoji/rdcGeoR")
library(rdcGeoR)

provinces <- provinces_rdc()

nrow(provinces)

str(provinces)
print(provinces)
print(provinces, n = Inf)

# Liste des 26 provinces de la RDC

liste_26_provinces <- data.frame(
  province = c(
    "Kinshasa",
    "Kongo Central",
    "Kwango",
    "Kwilu",
    "Mai-Ndombe",
    "Kasai",
    "Kasai Central",
    "Kasai Oriental",
    "Lomami",
    "Sankuru",
    "Maniema",
    "Sud-Kivu",
    "Nord-Kivu",
    "Ituri",
    "Haut-Uele",
    "Tshopo",
    "Bas-Uele",
    "Nord-Ubangi",
    "Mongala",
    "Sud-Ubangi",
    "Equateur",
    "Tshuapa",
    "Haut-Katanga",
    "Haut-Lomami",
    "Lualaba",
    "Tanganyika"
  )
)

# Vérifier le nombre de provinces
nrow(liste_26_provinces)

# Afficher la liste
print(liste_26_provinces)

# Fusionner les 26 provinces avec les signaux

carte_signaux <- liste_26_provinces %>%
  left_join(signaux_province, by = "province") %>%
  mutate(
    nombre_signaux = coalesce(nombre_signaux, 0L),
    total_cas = coalesce(total_cas, 0L)
  )

# Vérifier le résultat
nrow(carte_signaux)

# Afficher le tableau
print(carte_signaux)

# Nombre total de provinces
nrow(carte_signaux)

# Total des signaux
sum(carte_signaux$nombre_signaux)

# Total des cas suspects
sum(carte_signaux$total_cas)

# Provinces sans signal
carte_signaux %>%
  filter(nombre_signaux == 0)

ggplot(carte_signaux,
       aes(x = reorder(province, nombre_signaux),
           y = nombre_signaux,
           fill = nombre_signaux)) +
  
  geom_col() +
  
  coord_flip() +
  
  labs(
    title = "Signaux épidémiques par province",
    subtitle = "Les 26 provinces de la RDC",
    x = "Province",
    y = "Nombre de signaux",
    fill = "Signaux"
  ) +
  
  theme_minimal()

library(rdcGeoR)

"geometries_rdc" %in% getNamespaceExports("rdcGeoR")

provinces_geo <- rdcGeoR::geometries_rdc("provinces")

class(provinces_geo)

nrow(provinces_geo)

pays_geo <- rdcGeoR::geometries_rdc("pays")

print(pays_geo)

provinces_geo <- rdcGeoR::geometries_rdc(
  niveau = "provinces",
  telecharger = TRUE
)

print(provinces_geo)

library(sf)
library(ggplot2)

ggplot() +
  geom_sf(data = provinces_geo,
          fill = "lightblue",
          color = "black") +
  theme_minimal() +
  labs(
    title = "Carte administrative de la RDC",
    subtitle = "Délimitation des 26 provinces"
  )

library(sf)
library(ggplot2)
library(dplyr)

# 1. Recharger les géométries des 26 provinces
provinces_geo <- rdcGeoR::geometries_rdc(
  niveau = "provinces",
  telecharger = TRUE
)

# 2. Vérifier le nombre de provinces
cat("Nombre de provinces :",
    dplyr::n_distinct(provinces_geo$province), "\n")

# 3. Afficher les provinces
print(sort(unique(provinces_geo$province)))

# 4. Construire la carte complète
carte_rdc_26 <- ggplot() +
  geom_sf(
    data = provinces_geo,
    fill = "lightblue",
    color = "black",
    linewidth = 0.35
  ) +
  geom_sf_text(
    data = provinces_geo,
    aes(label = province),
    size = 2.5,
    check_overlap = FALSE
  ) +
  labs(
    title = "Carte administrative de la RDC",
    subtitle = "Les 26 provinces",
    caption = "Source : données géographiques rdcGeoR"
  ) +
  theme_minimal()

# 5. Afficher la carte
print(carte_rdc_26)

# 6. Enregistrer la carte
ggsave(
  "carte_RDC_26_provinces.png",
  plot = carte_rdc_26,
  width = 12,
  height = 10,
  dpi = 300
)

# MODULE 08 : LIMITES GEOGRAPHIQUES

library(sf)
library(ggplot2)

# Préparer les positions des noms des provinces
labels_geo <- st_point_on_surface(provinces_geo)

# Construire la carte avec les noms
carte_rdc <- ggplot() +
  geom_sf(data = provinces_geo,
          fill = "lightblue",
          color = "white") +
  geom_sf_text(data = labels_geo,
               aes(label = province),
               size = 2.5,
               check_overlap = TRUE) +
  labs(
    title = "Carte administrative de la RDC",
    subtitle = "Les 26 provinces"
  ) +
  theme_minimal()

# Afficher la carte
print(carte_rdc)

# Convertir les provinces en coordonnées projetées
provinces_proj <- st_transform(provinces_geo, 32734)

# Calculer les positions des noms
labels_proj <- st_point_on_surface(provinces_proj)

# Revenir aux coordonnées géographiques
labels_geo <- st_transform(labels_proj, 4326)

# MODULE 09 — INTÉGRATION DES SIGNAUX À LA CARTE

library(dplyr)
library(ggplot2)
library(sf)

# 1. Vérifier les noms des objets géographiques
ls()

# 2. Préparer les signaux par province
signaux_provinces <- epidemic_signals %>%
  group_by(province) %>%
  summarise(
    nombre_signaux = sum(nombre_signaux, na.rm = TRUE),
    .groups = "drop"
  )

# 3. Vérifier les noms des colonnes géographiques
names(provinces_geo)

# 4. Harmoniser les noms des provinces
signaux_provinces <- signaux_provinces %>%
  mutate(province = trimws(tolower(province)))

provinces_geo <- provinces_geo %>%
  mutate(province = trimws(tolower(province)))

# 5. Fusionner les données avec la carte
carte_signaux <- provinces_geo %>%
  left_join(signaux_provinces, by = "province") %>%
  mutate(
    niveau_signal = case_when(
      is.na(nombre_signaux) ~ "Données non disponibles",
      nombre_signaux == 0 ~ "Aucun signal",
      nombre_signaux <= 5 ~ "Faible",
      nombre_signaux <= 10 ~ "Modéré",
      nombre_signaux > 10 ~ "Élevé"
    )
  )

# 6. Construire la carte épidémiologique
carte_finale <- ggplot(carte_signaux) +
  geom_sf(aes(fill = niveau_signal), color = "white",
          linewidth = 0.3) +
  scale_fill_manual(
    values = c(
      "Données non disponibles" = "grey75",
      "Aucun signal" = "lightgreen",
      "Faible" = "green",
      "Modéré" = "yellow",
      "Élevé" = "red"
    )
  ) +
  labs(
    title = "Surveillance épidémiologique en RDC",
    subtitle = "Répartition des signaux par province",
    fill = "Niveau de signal",
    caption = "Source : Projet RDC Epidemic Surveillance"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    legend.position = "bottom"
  )

# 7. Afficher la carte
print(carte_finale)

# 8. Exporter la carte
dir.create("outputs/figures",
           recursive = TRUE,
           showWarnings = FALSE)

ggsave(
  "outputs/figures/carte_signaux_epidemiologiques_RDC.png",
  carte_finale,
  width = 12,
  height = 10,
  dpi = 300
)

normaliser_province <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- tolower(trimws(x))
  gsub("[^a-z0-9]", "", x)
}

provinces_non_correspondantes <- unique(
  epidemic_signals$province[
    !normaliser_province(epidemic_signals$province) %in%
      normaliser_province(provinces_geo$province)
  ]
)

provinces_non_correspondantes


epidemic_signals <- epidemic_signals %>%
  mutate(province_id = normaliser_province(province))

provinces_geo <- provinces_geo %>%
  mutate(province_id = normaliser_province(province))
library(dplyr)

epidemic_province <- epidemic_signals %>%
  group_by(province_id, maladie) %>%
  summarise(
    total_cas = sum(cas_suspects, na.rm = TRUE),
    moyenne_cas = mean(moyenne_cas, na.rm = TRUE),
    seuil_alerte = mean(seuil_alerte, na.rm = TRUE),
    .groups = "drop"
  )

head(epidemic_province)
nrow(epidemic_province)

carte_epi <- provinces_geo %>%
  left_join(epidemic_province, by = "province_id")
str(carte_epi)
head(carte_epi)
sum(!is.na(carte_epi$maladie))

# 1. Nombre total de lignes
nrow(carte_epi)

# 2. Nombre de provinces géographiques
n_distinct(carte_epi$province)

# 3. Nombre de provinces avec données
carte_epi %>%
  filter(!is.na(maladie)) %>%
  summarise(
    provinces_avec_donnees = n_distinct(province)
  )

# 4. Identifier les provinces sans données
carte_epi %>%
  filter(is.na(maladie)) %>%
  distinct(province)

library(ggplot2)
library(sf)
library(dplyr)
glimpse(carte_epi)
st_geometry_type(carte_epi)
st_crs(carte_epi)

names(provinces_geo)
names(epidemic_province)
head(provinces_geo$province_id)
head(epidemic_province$province_id)

packages <- c(
  "sf",
  "dplyr",
  "leaflet",
  "htmltools",
  "htmlwidgets"
)

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

library(sf)
library(dplyr)
library(leaflet)
library(htmltools)
library(htmlwidgets)

# Nom de la variable contenant les cas
col_cas <- "nombre_cas"

# Vérification
if (!col_cas %in% names(epidemic_province)) {
  stop("La colonne nombre_cas n'existe pas. Vérifie les noms des variables.")
}

# Préparation des données
epidemic_resume <- epidemic_province %>%
  mutate(
    cas_num = suppressWarnings(
      as.numeric(.data[[col_cas]])
    )
  ) %>%
  group_by(province_id) %>%
  summarise(
    cas_total = if (all(is.na(cas_num))) {
      NA_real_
    } else {
      sum(cas_num, na.rm = TRUE)
    },
    maladies = paste(
      unique(na.omit(as.character(maladie))),
      collapse = ", "
    ),
    .groups = "drop"
  )

# Fusion avec les données géographiques
carte_interactive <- provinces_geo %>%
  left_join(epidemic_resume, by = "province_id")

# Calcul des seuils relatifs
cas_positifs <- carte_interactive$cas_total[
  !is.na(carte_interactive$cas_total) &
    carte_interactive$cas_total > 0
]

if (length(cas_positifs) == 0) {
  stop("Aucun nombre de cas positif disponible.")
}

seuil1 <- as.numeric(
  quantile(cas_positifs, 0.33, na.rm = TRUE)
)

seuil2 <- as.numeric(
  quantile(cas_positifs, 0.66, na.rm = TRUE)
)

# Attribution des catégories
carte_interactive <- carte_interactive %>%
  mutate(
    niveau_alerte = case_when(
      is.na(cas_total) ~ "Données indisponibles",
      cas_total == 0 ~ "Aucun cas déclaré",
      cas_total <= seuil1 ~ "Vigilance",
      cas_total <= seuil2 ~ "Niveau modéré",
      cas_total > seuil2 ~ "Niveau élevé"
    )
  )

# Conversion en coordonnées géographiques
carte_interactive <- st_transform(
  carte_interactive,
  4326
)

# Palette de couleurs
pal <- colorFactor(
  palette = c(
    "grey80",
    "blue",
    "yellow",
    "orange",
    "red"
  ),
  levels = c(
    "Données indisponibles",
    "Aucun cas déclaré",
    "Vigilance",
    "Niveau modéré",
    "Niveau élevé"
  )
)

# Informations détaillées au clic
carte_interactive <- carte_interactive %>%
  mutate(
    popup_html = paste0(
      "<strong>Province : </strong>", htmlEscape(province),
      "<br><strong>Maladie(s) : </strong>",
      htmlEscape(ifelse(is.na(maladies), "Non renseignée", maladies)),
      "<br><strong>Nombre de cas : </strong>",
      ifelse(is.na(cas_total), "Indisponible", cas_total),
      "<br><strong>Niveau : </strong>",
      htmlEscape(niveau_alerte)
    )
  )

# Création de la carte
carte_leaflet <- leaflet(carte_interactive) %>%
  addProviderTiles(
    providers$CartoDB.Positron
  ) %>%
  addPolygons(
    fillColor = ~pal(niveau_alerte),
    fillOpacity = 0.75,
    color = "white",
    weight = 1,
    opacity = 1,
    popup = ~popup_html,
    label = ~paste0(province, " : ", ifelse(
      is.na(cas_total),
      "Données indisponibles",
      paste(cas_total, "cas")
    )),
    highlightOptions = highlightOptions(
      weight = 3,
      color = "black",
      fillOpacity = 0.9,
      bringToFront = TRUE
    )
  ) %>%
  addLegend(
    position = "bottomright",
    pal = pal,
    values = ~niveau_alerte,
    title = "Niveau de surveillance",
    opacity = 0.8
  )

# Afficher la carte
carte_leaflet

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

htmlwidgets::saveWidget(
  carte_leaflet,
  "outputs/figures/carte_interactive_RDC.html",
  selfcontained = TRUE
)

summary(carte_epi[, c("total_cas", "seuil_alerte")])
table(carte_epi$seuil_alerte, useNA = "ifany")
exists("carte_epi")
exists("provinces_geo")
names(carte_epi)
unique(carte_epi$seuil_alerte)
getwd()
list.files("outputs/figures", recursive = TRUE)

library(dplyr)
library(tidyr)

cases_26 <- data_test %>%
  group_by(province, maladie) %>%
  summarise(
    total_cas = sum(cas_suspects, na.rm = TRUE),
    total_confirmes = sum(cas_confirmes, na.rm = TRUE),
    total_deces = sum(deces, na.rm = TRUE),
    .groups = "drop"
  )

print(cases_26)

# Afficher de la carte finale

library(sf)
library(dplyr)
library(ggplot2)

# 1. Harmoniser les noms des provinces
normaliser_nom <- function(x) {
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  tolower(gsub("[^a-z0-9]", "", x))
}

# 2. Préparer la carte des 26 provinces
carte_base <- provinces_geo %>%
  st_transform(3857)

# 3. Associer les données des maladies aux provinces
points_maladies <- carte_base %>%
  mutate(province_key = normaliser_nom(province)) %>%
  inner_join(
    cases_26 %>%
      mutate(province_key = normaliser_nom(province)) %>%
      select(province_key, maladie, total_cas,
             total_confirmes, total_deces),
    by = "province_key"
  )

# 4. Calculer les positions des cercles
points_maladies <- st_point_on_surface(points_maladies)

coord <- st_coordinates(points_maladies)

points_maladies$x <- coord[, 1]
points_maladies$y <- coord[, 2]

# Décaler légèrement les cercles pour les distinguer
points_maladies <- points_maladies %>%
  mutate(
    decalage = case_when(
      maladie == "Cholera" ~ -18000,
      maladie == "Paludisme" ~ 0,
      maladie == "Rougeole" ~ 18000,
      TRUE ~ 0
    ),
    x_plot = x + decalage,
    y_plot = y
  )

# 5. Construire une seule carte
carte_finale <- ggplot() +
  
  geom_sf(
    data = carte_base,
    fill = "grey88",
    color = "white",
    linewidth = 0.35
  ) +
  
  geom_sf_text(
    data = carte_base,
    aes(label = province),
    size = 3,
    color = "black",
    check_overlap = FALSE
  ) +
  geom_point(
    data = points_maladies,
    aes(
      x = x_plot,
      y = y_plot,
      color = maladie,
      size = total_cas
    ),
    alpha = 0.9
  ) +
  
  geom_text(
    data = points_maladies,
    aes(
      x = x_plot,
      y = y_plot,
      label = total_cas,
      color = maladie
    ),
    nudge_y = 12000,
    size = 2.8,
    fontface = "bold",
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    name = "Maladies",
    values = c(
      "Cholera" = "#E53935",
      "Paludisme" = "#F9C80E",
      "Rougeole" = "#7B2CBF"
    )
  ) +
  
  scale_size_continuous(
    name = "Nombre de cas suspects",
    range = c(3, 8)
  ) +
  
  labs(
    title = "CARTE ÉPIDÉMIOLOGIQUE DE LA RDC",
    subtitle = "Distribution géographique du choléra, du paludisme et de la rougeole",
    caption = "Source : données du projet | Gris : données non disponibles"
  ) +
  
  coord_sf(datum = NA) +
  
  theme_void() +
  
  theme(
    plot.title = element_text(
      face = "bold", size = 16, hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 10, hjust = 0.5
    ),
    legend.position = "right",
    plot.caption = element_text(size = 8)
  )

# 6. Afficher la carte
print(carte_finale)

ggsave(
  "Carte_Epidemiologique_RDC.png",
  plot = carte_finale,
  width = 18,
  height = 16,
  units = "in",
  dpi = 300,
  bg = "white"
)

