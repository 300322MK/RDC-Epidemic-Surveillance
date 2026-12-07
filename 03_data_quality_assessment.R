
# MODULE 03 - DATA QUALITY ASSESSMENT


library(tidyverse)
library(janitor)

# Importer les donnees originales
surveillance <- read_csv(
  "data/synthetic/surveillance_rdc_2025.csv"
) %>%
  clean_names()

# Creer une copie pour les tests
data_test <- surveillance

# Introduire des erreurs artificielles
data_test$cas_suspects[1] <- NA

data_test$cas_confirmes[2] <-
  data_test$cas_suspects[2] + 5

data_test$deces[3] <-
  data_test$cas_confirmes[3] + 3

data_test$population[4] <- 0

data_test$semaine_epi[5] <- 54

data_test$rapports_recus[6] <- 2

# Introduire un doublon
data_test <- bind_rows(
  data_test,
  data_test[1, ]
)

# Verifier le nombre de lignes
nrow(data_test)

#Verification des valeurs manquantes

missing_values <- data_test %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_count"
  ) %>%
  filter(missing_count > 0)

print(missing_values)