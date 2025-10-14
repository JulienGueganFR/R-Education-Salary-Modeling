library(ggplot2)
library(readxl)

df = read_excel("raw_data/sujet1_clean.xlsx")

print(ggplot(df_clean, aes(x = salred)) +
  geom_density(fill = "lightblue", alpha = 0.5, color = "darkblue", linewidth = 1) +
  scale_x_log10(
    labels = scales::comma,            # format lisible : 1 000, 10 000, ...
    breaks = c(200, 1000, 2000, 5000, 10000, 25000, 100000)  # points clés sur l’axe
  ) +
  labs(title = "Distribution des salaires (échelle logarithmique)",
       x = "Salaire (€)",
       y = "Densité (log)") +
  theme_minimal(base_size = 14))
