library(readxl)
library(dplyr)
library(ggplot2)

# 1. Lire les données
df <- read_excel("raw_data/sujet1_clean.xlsx")

# 2. Définir le mapping
mapping <- c(
  "010" = -5,
  "100" = -4,
  "244" = -3,
  "253" = -2,
  "254" = -2,
  "344" = 0,
  "353" = -2,
  "354" = -1,
  "444" = 2,
  "540" = 2,
  "550" = 2,
  "640" = 3,
  "650" = 3,
  "740" = 5,
  "750" = 5,
  "760" = 5,
  "840" = 8
)

# 3. Appliquer le mapping
df <- df %>%
  mutate(
    diplome = mapping[as.character(CITE2011A)]
  )

# 4. Nettoyage : salaires positifs et diplômes non manquants
df_clean <- df %>%
  filter(!is.na(diplome), !is.na(salred), salred > 0) %>%
  mutate(log_salred = log(salred))

# 5. Régression linéaire
modele <- lm(log_salred ~ diplome, data = df_clean)
summary(modele)

# 6. Visualisation de la régression
print(ggplot(df_clean, aes(x = diplome, y = log_salred)) +
  geom_jitter(alpha = 0.2, width = 0.2) +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(
    title = "Effet du niveau de diplôme sur le log-salaire",
    x = "Niveau de diplôme (codé de -5 à 8)",
    y = "log(Salaire mensuel net)"
  ))
