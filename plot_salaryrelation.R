# ===================================================================
# SCRIPT D'ANALYSE DU SALAIRE MOYEN PAR NIVEAU DE DIPLÔME
# Auteur: Votre Nom
# Date: 14/10/2025
# ===================================================================

# --- Étape 1 : Chargement des bibliothèques nécessaires ---
# Si vous ne les avez pas, décommentez et exécutez la ligne suivante :
# install.packages(c("readxl", "dplyr", "ggplot2"))

library(readxl)
library(dplyr)
library(ggplot2)


# --- Étape 2 : Chargement des données ---
# Assurez-vous que le fichier Excel est dans le bon dossier.
tryCatch({
  df <- read_excel("raw_data/sujet1_clean.xlsx")
}, error = function(e) {
  stop("Le fichier 'raw_data/sujet1_clean.xlsx' n'a pas été trouvé. Veuillez vérifier le chemin d'accès.")
})

# --- Étape 3 : Préparation de la variable "Niveau d'étude" (AVEC L'ORDRE CORRIGÉ) ---
df_prepare <- df %>%
  mutate(
    # ... (le code case_when ne change pas) ...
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
                                   # === ICI : L'ORDRE A ÉTÉ AJUSTÉ ===
                                   levels = c("Aucun diplôme", "Primaire (CEP)", "Brevet (BEPC)",
                                              "CAP / BEP", "Bac général / techno", "Bac pro / BMA",
                                              "Accès Université (DAEU)", "DEUG", "BTS / DUT (Bac+2)",
                                              "Licence / Maîtrise - général", "Licence / Maîtrise - pro",
                                              "Master non différencié", # <-- Déplacé ici
                                              "Master recherche / DEA",
                                              "Master pro / DESS / Grande École",
                                              "Doctorat", 
                                              "Non défini"),
                                   ordered = TRUE)
  )
# --- Étape 4 : Calcul des salaires moyens par diplôme ---
# On crée un dataframe résumé pour le graphique.
salaires_moyens_clean <- df_prepare %>%
  # 1. On retire les diplômes "Non défini".
  filter(niveau_etude_detaille != "Non défini") %>%
  # 2. On retire les salaires manquants (NA) pour que le calcul de la moyenne fonctionne.
  filter(!is.na(salred)) %>%
  # 3. On groupe par niveau de diplôme.
  group_by(niveau_etude_detaille) %>%
  # 4. On calcule le salaire moyen pour chaque groupe.
  summarise(salaire_moyen = mean(salred))


# --- Étape 5 : Création du graphique (la "courbe" des salaires) ---
salaire_plot <- ggplot(salaires_moyens_clean, aes(x = niveau_etude_detaille, y = salaire_moyen)) +
  
  # On ajoute une ligne pour relier les points et montrer la progression
  geom_line(group = 1, color = "steelblue", size = 1) +
  
  # On ajoute des points pour marquer clairement la valeur de chaque catégorie
  geom_point(color = "red", size = 3) +
  
  # On ajoute le montant exact au-dessus de chaque point
  geom_text(aes(label = round(salaire_moyen, 0)), vjust = -1.2, size = 3.5) +
  
  # On étend l'axe Y de 15% vers le haut pour que les étiquettes ne soient pas coupées
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  
  # Titres et étiquettes des axes
  labs(
    title = "Salaire Moyen par Niveau de Diplôme",
    subtitle = "Visualisation de la progression du rendement de l'éducation",
    x = "Niveau d'Étude",
    y = "Salaire Moyen Estimé (€)"
  ) +
  
  # Thème et ajustements esthétiques
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    plot.title = element_text(face = "bold", size = 16),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    plot.margin = margin(1, 1, 1, 1, "cm")
  )


# --- Étape 6 : Affichage du graphique ---
print(salaire_plot)


# --- (Optionnel) Étape 7 : Sauvegarde du graphique dans un fichier ---
# Décommentez la ligne suivante pour sauvegarder le graphique en haute résolution.
# ggsave("salaire_moyen_par_diplome.png", plot = salaire_plot, width = 12, height = 8, dpi = 300)

# Fin du script.