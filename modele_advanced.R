# install.packages(c("readxl", "dplyr", "ggplot2")) # À exécuter si les packages ne sont pas installés

library(readxl)
library(dplyr)
library(ggplot2)

# --- Chargement des données (inchangé) ---
df <- read_excel("raw_data/sujet1_clean.xlsx")

# --- Remappage détaillé de la variable d'étude ---
df_analyse_detaillee <- df %>%
  mutate(
    # On crée une nouvelle variable "niveau_etude_detaille"
    niveau_etude_detaille = case_when(
      CITE2011A == 010 ~ "Aucun diplôme",
      CITE2011A == 100 ~ "Primaire (CEP)",
      CITE2011A == 244 ~ "Brevet (BEPC)",
      CITE2011A %in% c(253, 254, 353) ~ "CAP / BEP", # Regroupement de diplômes pro de même niveau
      CITE2011A == 344 ~ "Bac général / techno",
      CITE2011A == 354 ~ "Bac pro / BMA",
      CITE2011A == 444 ~ "Accès Université (DAEU)",
      CITE2011A == 540 ~ "DEUG",
      CITE2011A == 550 ~ "BTS / DUT (Bac+2)",
      CITE2011A == 640 ~ "Licence / Maîtrise - général",
      CITE2011A == 650 ~ "Licence / Maîtrise - pro",
      CITE2011A == 740 ~ "Master recherche / DEA",
      CITE2011A == 750 ~ "Master pro / DESS / Grande École",
      CITE2011A == 760 ~ "Master non différencié",
      CITE2011A == 840 ~ "Doctorat",
      TRUE ~ "Non défini"
    )
  ) %>%
  # On transforme en facteur ordonné en respectant la hiérarchie précise
  mutate(
    niveau_etude_detaille = factor(niveau_etude_detaille,
                                   levels = c("Aucun diplôme", "Primaire (CEP)", "Brevet (BEPC)",
                                              "CAP / BEP", "Bac général / techno", "Bac pro / BMA",
                                              "Accès Université (DAEU)", "DEUG", "BTS / DUT (Bac+2)",
                                              "Licence / Maîtrise - général", "Licence / Maîtrise - pro",
                                              "Master recherche / DEA", "Master pro / DESS / Grande École",
                                              "Master non différencié", "Doctorat"),
                                   ordered = TRUE)
  )

# On vérifie le résultat
# La commande 'levels' nous montre bien toutes les nouvelles catégories dans l'ordre
levels = levels(df_analyse_detaillee$niveau_etude_detaille)