library(tidyverse)
library(psych)          # alpha de Cronbach, describe
library(car)            # tests de Levene
library(ggpubr)         # ggplot2 + tests stats
library(corrplot)       # heatmap corrélation
library(nortest)        # tests de normalité (Anderson-Darling)

df <- readRDS("data/processed/df_clean.rds")

# ═══════════════════════════════════════════════════════════════
# 3.1 STATISTIQUES DESCRIPTIVES
# ═══════════════════════════════════════════════════════════════

# Vue d'ensemble
summary_stats <- df %>%
  select(age, experience_annees, score_global,
         anxiete_cognitive, anxiete_somatique, confiance_soi) %>%
  describe() %>%           # psych::describe donne mean, sd, median, min, max, skew, kurtosis
  as.data.frame() %>%
  round(3)

print(summary_stats)

# Distribution du sexe
table(df$sexe)

# Distribution de l'anxiété globale
df %>%
  count(groupe_anxiete) %>%
  mutate(pct = round(n / sum(n) * 100, 1))


# ═══════════════════════════════════════════════════════════════
# 3.2 FIABILITÉ — ALPHA DE CRONBACH
# ═══════════════════════════════════════════════════════════════

items_cognitifs  <- df %>% select(A1, A2, A6, A9, A10, A13, A15)
items_somatiques <- df %>% select(A3, A4, A7, A8, A11, A14, A16, A17)
items_confiance  <- df %>% select(A5, A12)

alpha_cog  <- psych::alpha(items_cognitifs)
alpha_som  <- psych::alpha(items_somatiques)
alpha_conf <- psych::alpha(items_confiance)

cat("Alpha Cronbach — Anxiété cognitive  :", round(alpha_cog$total$raw_alpha, 3), "\n")
cat("Alpha Cronbach — Anxiété somatique  :", round(alpha_som$total$raw_alpha, 3), "\n")
cat("Alpha Cronbach — Confiance en soi   :", round(alpha_conf$total$raw_alpha, 3), "\n")
# Interprétation : > 0.70 = acceptable, > 0.80 = bon, > 0.90 = excellent


# ═══════════════════════════════════════════════════════════════
# 3.3 TESTS DE NORMALITÉ
# ═══════════════════════════════════════════════════════════════

variables_test <- c("score_global", "anxiete_cognitive", "anxiete_somatique", "confiance_soi")

normalite_results <- map_dfr(variables_test, function(var) {
  x <- df[[var]]
  sw <- shapiro.test(x)          # Shapiro-Wilk (n < 50 idéal mais utilisable jusqu'à 100)
  ad <- nortest::ad.test(x)      # Anderson-Darling (plus puissant pour n > 50)
  tibble(
    variable = var,
    n = sum(!is.na(x)),
    W_shapiro = round(sw$statistic, 4),
    p_shapiro  = round(sw$p.value, 4),
    A_anderson = round(ad$statistic, 4),
    p_anderson = round(ad$p.value, 4),
    normale    = if_else(sw$p.value > 0.05, "Oui", "Non")
  )
})

print(normalite_results)
# Si p > 0.05 → distribution normale → utiliser t-test, Pearson
# Si p < 0.05 → non normale → utiliser Mann-Whitney, Spearman


# ═══════════════════════════════════════════════════════════════
# 3.4 COMPARAISON PAR SEXE (t-test ou Mann-Whitney)
# ═══════════════════════════════════════════════════════════════

# Test de Levene pour l'égalité des variances
levene_cog <- car::leveneTest(anxiete_cognitive ~ sexe, data = df)
cat("Test de Levene (var. égales ?) p =", round(levene_cog$`Pr(>F)`[1], 4), "\n")

# t-test de Welch (robuste à l'inégalité des variances)
t_cognitif  <- t.test(anxiete_cognitive ~ sexe, data = df, var.equal = FALSE)
t_somatique <- t.test(anxiete_somatique ~ sexe, data = df, var.equal = FALSE)
t_confiance <- t.test(confiance_soi     ~ sexe, data = df, var.equal = FALSE)

# Alternative non-paramétrique si non-normalité
mw_cognitif <- wilcox.test(anxiete_cognitive ~ sexe, data = df)

# Taille d'effet — Cohen's d
cohen_d <- function(x, group) {
  means <- tapply(x, group, mean, na.rm = TRUE)
  sds   <- tapply(x, group, sd, na.rm = TRUE)
  ns    <- tapply(x, !is.na(x), sum)
  sp    <- sqrt(mean(sds^2))
  abs(diff(means)) / sp
}

cat("Cohen's d (anxiété cognitive) :", round(cohen_d(df$anxiete_cognitive, df$sexe), 3), "\n")
# Interprétation : 0.2 = petit, 0.5 = moyen, 0.8 = grand


# ═══════════════════════════════════════════════════════════════
# 3.5 CORRÉLATIONS
# ═══════════════════════════════════════════════════════════════

vars_corr <- df %>%
  select(age, experience_annees, score_global,
         anxiete_cognitive, anxiete_somatique, confiance_soi)

# Matrice de corrélation de Pearson
cor_matrix <- cor(vars_corr, use = "pairwise.complete.obs", method = "pearson")
cor_pvalues <- psych::corr.test(vars_corr, method = "pearson")$p

print(round(cor_matrix, 2))

# Visualisation
png("outputs/figures/heatmap_correlation.png", width = 800, height = 700)
corrplot::corrplot(cor_matrix,
                   method  = "color",
                   type    = "upper",
                   tl.col  = "black",
                   addCoef.col = "black",
                   number.cex  = 0.8,
                   p.mat   = cor_pvalues,
                   sig.level = 0.05,
                   insig   = "blank",  # cache les corrélations non significatives
                   title   = "Matrice de corrélation — Anxiété pré-compétitive"
)
dev.off()


# ═══════════════════════════════════════════════════════════════
# 3.6 RÉGRESSION LINÉAIRE
# ═══════════════════════════════════════════════════════════════

# Modèle 1 : prédire le score global par les sous-échelles
modele1 <- lm(score_global ~ anxiete_cognitive + anxiete_somatique + confiance_soi, data = df)
summary(modele1)

# Modèle 2 : ajout de l'âge et de l'expérience
modele2 <- lm(score_global ~ anxiete_cognitive + anxiete_somatique + confiance_soi +
                age + experience_annees, data = df)
summary(modele2)

# Comparaison des modèles
anova(modele1, modele2)

# Diagnostics
par(mfrow = c(2, 2))
plot(modele2)          # Résidus, Q-Q plot, homoscédasticité
par(mfrow = c(1, 1))

# Coefficients standardisés (bêtas) — plus comparables entre elles
library(lm.beta)
lm.beta::lm.beta(modele2)


# ═══════════════════════════════════════════════════════════════
# 3.7 VISUALISATIONS PRINCIPALES
# ═══════════════════════════════════════════════════════════════

# Palette couleurs
palette_anxiete <- c("Faible" = "#4DAF7C", "Modérée" = "#E6A817", "Élevée" = "#E05252")

# — Histogramme score global
p1 <- ggplot(df, aes(x = score_global, fill = groupe_anxiete)) +
  geom_histogram(binwidth = 1, color = "white", alpha = 0.9) +
  scale_fill_manual(values = palette_anxiete) +
  labs(title = "Distribution du score d'anxiété global",
       x = "Score (0–10)", y = "Nombre de joueuses", fill = "Niveau") +
  theme_minimal(base_size = 13)

# — Boxplot des sous-échelles par sexe

df_long <- df %>%
  pivot_longer(
    c(anxiete_cognitive, anxiete_somatique, confiance_soi),
    names_to = "dimension",
    values_to = "score"
  ) %>%
  mutate(
    dimension = dplyr::recode(
      dimension,
      "anxiete_cognitive" = "Anxiété cognitive",
      "anxiete_somatique" = "Anxiété somatique",
      "confiance_soi"     = "Confiance en soi"
    )
  )

p2 <- ggplot(df_long, aes(x = dimension, y = score, fill = sexe)) +
  geom_boxplot(alpha = 0.8, outlier.shape = 21) +
  geom_jitter(aes(color = sexe), width = 0.15, alpha = 0.4, size = 1.5) +
  labs(title = "Scores par dimension et par sexe",
       x = NULL, y = "Score moyen (1–5)", fill = "Sexe", color = "Sexe") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")

# — Scatter : expérience vs anxiété cognitive
p3 <- ggplot(df, aes(x = experience_annees, y = anxiete_cognitive)) +
  geom_point(aes(color = groupe_anxiete), alpha = 0.7, size = 2.5) +
  geom_smooth(method = "lm", se = TRUE, color = "#4A6FA5") +
  scale_color_manual(values = palette_anxiete) +
  labs(title = "Expérience et anxiété cognitive",
       x = "Années de pratique", y = "Score anxiété cognitive", color = "Niveau") +
  theme_minimal(base_size = 13)

# Sauvegarde
ggsave("outputs/figures/histogramme_score.png", p1, width = 8, height = 5, dpi = 150)
ggsave("outputs/figures/boxplot_dimensions.png", p2, width = 10, height = 6, dpi = 150)
ggsave("outputs/figures/scatter_experience.png", p3, width = 8, height = 5, dpi = 150)

