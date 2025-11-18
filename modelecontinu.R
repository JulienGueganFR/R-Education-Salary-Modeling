# --- Préparation pour le modèle "continu" (Mincer) ---

# On crée une nouvelle data.frame pour ce modèle
df_mincer <- df %>%
  mutate(
    # On crée une variable numérique "annees_etude"
    # C'est une approximation basée sur le système français
    annees_etude = case_when(
      CITE2011A == 010 ~ 5,  # Primaire non complété / Aucun
      CITE2011A == 100 ~ 5,  # Primaire (CEP) ~ CM2 = 5 ans
      CITE2011A == 244 ~ 9,  # Brevet (BEPC) ~ 3ème = 9 ans
      CITE2011A %in% c(253, 254, 353) ~ 11, # CAP / BEP ~ 11 ans (souvent 2 ans après 3ème)
      CITE2011A == 344 ~ 12, # Bac général / techno = 12 ans
      CITE2011A == 354 ~ 12, # Bac pro / BMA = 12 ans
      CITE2011A == 444 ~ 12, # Accès Université (DAEU) = niveau Bac
      CITE2011A == 540 ~ 14, # DEUG = Bac+2
      CITE2011A == 550 ~ 14, # BTS / DUT = Bac+2
      CITE2011A == 640 ~ 15, # Licence = Bac+3
      CITE2011A == 650 ~ 15, # Licence pro = Bac+3
      CITE2011A == 740 ~ 17, # Master recherche / DEA = Bac+5
      CITE2011A == 750 ~ 17, # Master pro / DESS = Bac+5
      CITE2011A == 760 ~ 17, # Master non différencié = Bac+5
      CITE2011A == 840 ~ 20, # Doctorat = Bac+8 (12+3+2+3)
      TRUE ~ NA_real_ # On met NA (Not Available) pour "Non défini"
    )
  ) %>%
  # On filtre les NA (ceux qu'on vient de créer et ceux du salaire)
  # et les salaires nuls
  filter(!is.na(annees_etude) & !is.na(salred) & salred > 0)


# --- Lancement du modèle continu (type Mincer simple) ---
modele_mincer_simple <- lm(log(salred) ~ annees_etude, data = df_mincer)

# --- Affichage des résultats ---
summary(modele_mincer_simple)
