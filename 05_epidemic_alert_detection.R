
# MODULE 05 : DETECTION DES SIGNAUX D'ALERTE EPIDEMIOLOGIQUES
# Projet : RDC Epidemiological Surveillance
# Auteur : Moise Kalala

# 1. Chargement des packages
library(dplyr)
library(ggplot2)
library(readr)

# 2. Chargement des données
surveillance <- read_csv(
  "data/synthetic/surveillance_rdc_2025.csv",
  show_col_types = FALSE
)

# 3. Agrégation hebdomadaire par province et maladie
weekly_alerts <- surveillance %>%
  group_by(province, maladie, semaine_epi) %>%
  summarise(
    cas_suspects = sum(cas_suspects, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(province, maladie, semaine_epi)

# 4. Calcul de la moyenne et de l'écart-type historiques
weekly_alerts <- weekly_alerts %>%
  group_by(province, maladie) %>%
  mutate(
    moyenne_historique = lag(
      cummean(cas_suspects)
    ),
    ecart_type_historique = lag(
      cummean(cas_suspects^2) -
        cummean(cas_suspects)^2
    )^0.5,
    seuil_alerte = moyenne_historique +
      2 * ecart_type_historique
  ) %>%
  ungroup()

# 5. Identification des signaux
weekly_alerts <- weekly_alerts %>%
  mutate(
    signal_alerte = case_when(
      is.na(seuil_alerte) ~ "Données insuffisantes",
      cas_suspects > seuil_alerte ~ "Signal détecté",
      TRUE ~ "Pas de signal"
    )
  )

# 6. Extraction des alertes
alerts_detected <- weekly_alerts %>%
  filter(signal_alerte == "Signal détecté")

# 7. Affichage des résultats
print(
  alerts_detected %>%
    select(
      province,
      maladie,
      semaine_epi,
      cas_suspects,
      moyenne_historique,
      seuil_alerte
    )
)

# 8. Exportation des résultats
dir.create("outputs/tables", showWarnings = FALSE)

write_csv(
  weekly_alerts,
  "outputs/tables/weekly_epidemic_alerts.csv"
)

write_csv(
  alerts_detected,
  "outputs/tables/detected_epidemic_alerts.csv"
)

# 9. Graphique des signaux détectés
alert_plot <- ggplot(
  weekly_alerts,
  aes(
    x = semaine_epi,
    y = cas_suspects,
    color = signal_alerte
  )
) +
  geom_line() +
  geom_point() +
  facet_wrap(~ maladie, scales = "free_y") +
  labs(
    title = "Epidemiological Alert Detection - DRC",
    subtitle = "Synthetic surveillance data",
    x = "Epidemiological week",
    y = "Suspected cases",
    color = "Alert status"
  ) +
  theme_minimal()

ggsave(
  "outputs/figures/epidemic_alert_detection.png",
  plot = alert_plot,
  width = 12,
  height = 7,
  dpi = 300
)

# 4. Calcul de la référence historique
weekly_alerts <- weekly_alerts %>%
  group_by(province, maladie) %>%
  mutate(
    nombre_semaines_historiques = row_number() - 1,
    
    moyenne_historique = sapply(
      row_number(),
      function(i) {
        if (i <= 4) {
          NA_real_
        } else {
          mean(cas_suspects[1:(i - 1)], na.rm = TRUE)
        }
      }
    ),
    
    ecart_type_historique = sapply(
      row_number(),
      function(i) {
        if (i <= 4) {
          NA_real_
        } else {
          sd(cas_suspects[1:(i - 1)], na.rm = TRUE)
        }
      }
    ),
    
    seuil_alerte = moyenne_historique +
      2 * ecart_type_historique
  ) %>%
  ungroup()

# 5. Identification des signaux
weekly_alerts <- weekly_alerts %>%
  mutate(
    signal_alerte = case_when(
      nombre_semaines_historiques < 4 ~
        "Données insuffisantes",
      
      is.na(seuil_alerte) ~
        "Données insuffisantes",
      
      cas_suspects > seuil_alerte ~
        "Signal détecté",
      
      TRUE ~ "Pas de signal"
    )
  )

table(weekly_alerts$signal_alerte)

file.exists("outputs/tables/weekly_epidemic_alerts.csv")
file.exists("outputs/tables/detected_epidemic_alerts.csv")
file.exists("outputs/figures/epidemic_alert_detection.png")