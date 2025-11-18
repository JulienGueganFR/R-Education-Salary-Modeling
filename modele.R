library(readxl)
library(dplyr)

tryCatch({
  df <- read_excel("raw_data/sujet1_clean.xlsx")
}, error = function(e) {
  stop("Le fichier 'raw_data/sujet1_clean.xlsx' n'a pas été trouvé. Veuillez vérifier le chemin d'accès.")
})

df_prepare <- df %>%
  mutate(
    niveau_etude_detaille = case_when(
      CITE2011A == 010 ~ "Aucun diplôme",
      CITE2011A == 100 ~ "Primaire (CEP)",
      CITE2011A == 244 ~ "Brevet (BEPC)",
      CITE2011A %in% c(253, 254, 353) ~ "CAP / BEP",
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
  mutate(
    niveau_etude_detaille = factor(niveau_etude_detaille,
                                   levels = c("Aucun diplôme", "Primaire (CEP)", "Brevet (BEPC)",
                                              "CAP / BEP", "Bac général / techno", "Bac pro / BMA",
                                              "Accès Université (DAEU)", "DEUG", "BTS / DUT (Bac+2)",
                                              "Licence / Maîtrise - général", "Licence / Maîtrise - pro",
                                              "Master recherche / DEA", "Master pro / DESS / Grande École",
                                              "Master non différencié", "Doctorat"),
                                   ordered = FALSE)
  )

df_model <- df_prepare %>%
  filter(niveau_etude_detaille != "Non défini" & !is.na(salred) & salred > 0)

modele_rendement_education <- lm(log(salred) ~ niveau_etude_detaille, data = df_model)

 summary(modele_rendement_education)
 