# ===================================================================
# SCRIPT D'ANALYSE ÉCONOMÉTRIQUE : RENDEMENT DE L'ÉDUCATION SUR LE SALAIRE
# Auteur: Votre Nom
# Date: 14/10/2025
# ===================================================================

# --- Étape 1 : Chargement des bibliothèques nécessaires ---
# install.packages(c("readxl", "dplyr"))
library(readxl)
library(dplyr)

# --- Étape 2 : Chargement des données ---
tryCatch({
  df <- read_excel("raw_data/sujet1_clean.xlsx")
}, error = function(e) {
  stop("Le fichier 'raw_data/sujet1_clean.xlsx' n'a pas été trouvé. Veuillez vérifier le chemin d'accès.")
})

# --- Étape 3 : Préparation de la variable "Niveau d'étude" ---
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
  # On s'assure que la variable est un facteur avec le bon ordre de base
  mutate(
    niveau_etude_detaille = factor(niveau_etude_detaille,
                                   levels = c("Aucun diplôme", "Primaire (CEP)", "Brevet (BEPC)",
                                              "CAP / BEP", "Bac général / techno", "Bac pro / BMA",
                                              "Accès Université (DAEU)", "DEUG", "BTS / DUT (Bac+2)",
                                              "Licence / Maîtrise - général", "Licence / Maîtrise - pro",
                                              "Master recherche / DEA", "Master pro / DESS / Grande École",
                                              "Master non différencié", "Doctorat"),
                                   ordered = FALSE) # IMPORTANT: ordered = FALSE pour la régression
  )

# --- Étape 4 : Préparation des données pour la régression ---
# On crée un jeu de données final, sans valeurs manquantes pour les variables du modèle.
df_model <- df_prepare %>%
  filter(niveau_etude_detaille != "Non défini" & !is.na(salred) & salred > 0)
# Le filtre salred > 0 est une sécurité pour le log() qui n'accepte pas les valeurs <= 0.


# --- Étape 5 : Estimation du modèle de régression log-linéaire ---
# On modélise le logarithme du salaire en fonction du niveau d'étude.
# Le modèle log-lin permet d'interpréter les coefficients comme des rendements en pourcentage.
modele_rendement_education <- lm(log(salred) ~ niveau_etude_detaille, data = df_model)


# --- Étape 6 : Affichage du tableau de résultats complet ---
# C'est ce tableau que vous devez me fournir.
summary(modele_rendement_education)
