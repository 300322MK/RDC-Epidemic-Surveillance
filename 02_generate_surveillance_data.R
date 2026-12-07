
# PROJECT: RDC EPIDEMIC INTELLIGENCE
# MODULE 02: GENERATION OF SURVEILLANCE DATA
# PURPOSE: Create a synthetic epidemiological dataset


# 1. Load packages
library(tidyverse)
library(lubridate)
library(janitor)

# 2. Reproducibility
set.seed(2026)

# 3. Define provinces
provinces <- c(
  "Kinshasa",
  "Kongo Central",
  "Kasai",
  "Kasai Central",
  "Haut-Katanga",
  "Nord-Kivu"
)

# 4. Create illustrative health zones
zones <- expand_grid(
  province = provinces,
  zone_number = 1:3
) %>%
  mutate(
    zone_id = paste0("ZS_", row_number()),
    zone_sante = paste0("Zone_", zone_number)
  ) %>%
  select(zone_id, province, zone_sante)

# 5. Assign a population to each health zone
zones <- zones %>%
  mutate(
    population = sample(
      100000:300000,
      n(),
      replace = TRUE
    )
  )

# 6. Define diseases
diseases <- c(
  "Cholera",
  "Rougeole",
  "Paludisme"
)

# 7. Create surveillance periods
weeks <- tibble(
  annee = 2025,
  semaine_epi = 1:52
) %>%
  mutate(
    date_debut = as.Date("2024-12-30") +
      (semaine_epi - 1) * 7
  )

# 8. Combine all dimensions
surveillance <- crossing(
  zones,
  maladie = diseases,
  weeks
)

# 9. Generate synthetic suspected cases
surveillance <- surveillance %>%
  mutate(
    baseline = case_when(
      maladie == "Cholera" ~ 3,
      maladie == "Rougeole" ~ 6,
      maladie == "Paludisme" ~ 45
    ),
    
    outbreak_factor = if_else(
      maladie == "Cholera" &
        zone_id == "ZS_01" &
        semaine_epi >= 25 &
        semaine_epi <= 30,
      4,
      1
    ),
    
    cas_suspects = rpois(
      n(),
      lambda = baseline * outbreak_factor
    )
  )

# 10. Generate confirmed cases
surveillance <- surveillance %>%
  mutate(
    cas_confirmes = rbinom(
      n(),
      size = cas_suspects,
      prob = 0.65
    )
  )

# 11. Generate deaths
surveillance <- surveillance %>%
  mutate(
    deces = rbinom(
      n(),
      size = cas_confirmes,
      prob = 0.02
    )
  )

# 12. Generate reporting information
surveillance <- surveillance %>%
  mutate(
    rapports_attendus = 1,
    rapports_recus = rbinom(
      n(),
      size = 1,
      prob = 0.90
    )
  )

# 13. Add population information
surveillance <- surveillance %>%
  select(
    zone_id,
    province,
    zone_sante,
    maladie,
    annee,
    semaine_epi,
    date_debut,
    cas_suspects,
    cas_confirmes,
    deces,
    population,
    rapports_attendus,
    rapports_recus
  )

# 14. Check the dataset
glimpse(surveillance)

# 15. Save the dataset
write_csv(
  surveillance,
  "data/synthetic/surveillance_rdc_2025.csv"
)

# 16. Display confirmation
cat("Synthetic surveillance dataset created successfully!\n")
cat("Number of observations:", nrow(surveillance), "\n")

#Verification de la cohérence des cas
surveillance %>%
  summarise(
    cas_suspects = sum(cas_suspects),
    cas_confirmes = sum(cas_confirmes),
    deces = sum(deces)
  )
