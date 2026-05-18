install.packages("renv")
renv::init()          # Initialise l'environnement
renv::snapshot()      # Enregistre toutes les dépendances

library(tidyverse)
library(readxl)
library(janitor)

# ── 1. Import ──────────────────────────────────────────────────────────────
df_raw <- read_excel("data/raw/Maîtriser le terrain avant le coup d'envoi.xlsx")

# ── 2. Sélection et renommage des colonnes utiles ──────────────────────────
# Les 17 items Likert sont dans les colonnes "Affirmation 1" à "Affirmation 117"
# Les questions associées (pour référence) :
items_questions <- c(
  "A1"  = "Peur de faire des erreurs",
  "A2"  = "S'attarder sur les imperfections",
  "A3"  = "Physiquement tendu",
  "A4"  = "Oppression dans la poitrine",
  "A5"  = "Confiance en sa capacité à réussir",   # confiance
  "A6"  = "S'inquiète de ce qui peut arriver",
  "A7"  = "Tremble",
  "A8"  = "Estomac noué",
  "A9"  = "Inquiète des résultats",
  "A10" = "Inquiète des attentes des autres",
  "A11" = "Cœur qui bat vite",
  "A12" = "Sait qu'elle peut atteindre son objectif", # confiance
  "A13" = "Craint de ne pas donner le meilleur",
  "A14" = "Boule dans la gorge",
  "A15" = "Inquiète des conséquences d'un échec",
  "A16" = "Corps tendu",
  "A17" = "Mains moites"
)

# ── 3. Extraction des colonnes Affirmation ────────────────────────────────
aff_cols <- paste0("Affirmation 1", c("", 2:9, 10:17))  # "Affirmation 1" à "Affirmation 117"

df <- df_raw %>%
  select(
    id = ID,
    sexe = Sexe,
    date_naissance = `Date de naissance`,
    annee_debut = `Année de début de pratique du football`,
    all_of(setNames(aff_cols, paste0("A", 1:17))),
    score_global = starts_with("Sur une échelle"),
    difficultes = starts_with("Avant un match, ressens-tu"),
    niveau = starts_with("Si oui, à quel niveau")
  )

# ── 4. Recodage Likert ─────────────────────────────────────────────────────
likert_map <- c(
  "Désaccord complet"      = 1,
  "Désaccord partiel"      = 2,
  "Ni accord ni désaccord" = 3,
  "Accord partiel"         = 4,
  "Accord complet"         = 5
)

df <- df %>%
  mutate(across(A1:A17, ~ likert_map[.x]))

# ── 5. Calcul des sous-échelles CSAI-2 ────────────────────────────────────
# Anxiété cognitive  : inquiétudes, peur de l'échec (items A1, A2, A6, A9, A10, A13, A15)
# Anxiété somatique  : symptômes physiques         (items A3, A4, A7, A8, A11, A14, A16, A17)
# Confiance en soi   : croyances positives          (items A5, A12)

df <- df %>%
  mutate(
    age = as.numeric(difftime(Sys.Date(), date_naissance, units = "days")) / 365.25,
    annee_debut = as.numeric(annee_debut),
    experience_annees = as.numeric(format(Sys.Date(), "%Y")) - annee_debut,
    
    # Sous-échelles
    anxiete_cognitive  = rowMeans(select(., A1, A2, A6, A9, A10, A13, A15), na.rm = TRUE),
    anxiete_somatique  = rowMeans(select(., A3, A4, A7, A8, A11, A14, A16, A17), na.rm = TRUE),
    confiance_soi      = rowMeans(select(., A5, A12), na.rm = TRUE),
    
    # Score total anxiété (items hors confiance, inversée)
    score_total = rowMeans(select(., A1:A17), na.rm = TRUE),
    
    # Catégories
    groupe_anxiete = case_when(
      score_global <= 3  ~ "Faible",
      score_global <= 6  ~ "Modérée",
      score_global >= 7  ~ "Élevée"
    ) %>% factor(levels = c("Faible", "Modérée", "Élevée")),
    
    sexe = factor(sexe),
    difficultes_bin = if_else(str_starts(difficultes, "Non"), "Non", "Oui") %>% factor()
  )

# ── 6. Sauvegarde ─────────────────────────────────────────────────────────
saveRDS(df, "data/processed/df_clean.rds")
write_csv(df, "data/processed/df_clean.csv")

cat("✓ Nettoyage terminé :", nrow(df), "observations,", ncol(df), "variables\n")
