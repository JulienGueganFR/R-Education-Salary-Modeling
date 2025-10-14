library(dplyr)
library(ggplot2)

# --- 1️⃣ Définir le mapping manuel ---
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

# --- 2️⃣ Appliquer le mapping sur ta colonne CITE2001A ---
df_clean <- df_clean %>%
  mutate(niveau = mapping[as.character(CITE2001A)])

# --- 3️⃣ Compter les occurrences par niveau ---
df_counts <- df_clean %>%
  group_by(niveau) %>%
  summarise(n = n()) %>%
  arrange(niveau)

# --- 4️⃣ Plot en diagramme en bâtons ---
print(ggplot(df_counts, aes(x = factor(niveau, levels = sort(unique(niveau))), y = n)) +
  geom_col(fill = "steelblue", color = "black", width = 0.7) +
  geom_text(aes(label = n), vjust = -0.3, size = 4) +
  labs(title = "Répartition des niveaux de diplôme",
       x = "Niveau de diplôme (codé de -5 à 8)",
       y = "Nombre d’occurrences") +
  theme_minimal(base_size = 14))
