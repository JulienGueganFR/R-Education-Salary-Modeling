# ===================================================================
# SCRIPT D'ANALYSE DE LA DISTRIBUTION DES NIVEAUX DE DIPLÔME
# Auteur: Votre Nom
# Date: 14/10/2025
# ===================================================================

# --- Étape 1 : Chargement des bibliothèques nécessaires ---
# install.packages(c("readxl", "dplyr", "ggplot2"))
library(readxl)
library(dplyr)
library(ggplot2)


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
  mutate(
    niveau_etude_detaille = factor(niveau_etude_detaille,
                                   levels = c("Aucun diplôme", "Primaire (CEP)", "Brevet (BEPC)",
                                              "CAP / BEP", "Bac général / techno", "Bac pro / BMA",
                                              "Accès Université (DAEU)", "DEUG", "BTS / DUT (Bac+2)",
                                              "Licence / Maîtrise - général", "Licence / Maîtrise - pro",
                                              "Master recherche / DEA", "Master pro / DESS / Grande École",
                                              "Master non différencié", "Doctorat", "Non défini"),
                                   ordered = TRUE)
  )


# --- Étape 4 : Nettoyage des données pour la visualisation ---
df_final_plot <- df_prepare %>%
  filter(niveau_etude_detaille != "Non défini")


# --- Étape 5 : Création du graphique en bâtons (corrigé) ---
distribution_plot <- ggplot(df_final_plot, aes(x = niveau_etude_detaille)) +
  
  geom_bar(fill = "cornflowerblue", color = "black", alpha = 0.8) +
  
  geom_text(stat = 'count', aes(label = ..count..), vjust = -0.5, size = 3.5) +
  
  # On étend l'axe Y de 10% vers le haut pour laisser de la place aux étiquettes.
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  
  labs(
    title = "Distribution des Individus par Niveau de Diplôme",
    subtitle = "Effectif de chaque catégorie dans l'échantillon analysé",
    x = "Niveau d'Étude",
    y = "Nombre de Personnes"
  ) +
  
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    plot.title = element_text(face = "bold", size = 16),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    plot.margin = margin(1, 1, 1, 1, "cm")
  )


# --- Étape 6 : Affichage du graphique ---
print(distribution_plot)


# --- (Optionnel) Étape 7 : Sauvegarde du graphique dans un fichier ---
# ggsave("distribution_diplomes_final.png", plot = distribution_plot, width = 12, height = 8, dpi = 300)