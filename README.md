# Anxiété pré-compétitive chez les joueuses de football

## Objectif
Analyse statistique de l'anxiété de compétition auprès de 102 joueuses de football
(questionnaire CSAI-2 adapté), avec dashboard interactif R Shiny.

## Structure
```
anxiety_football/
├── data/        ← données brutes et nettoyées
├── R/           ← scripts d'analyse
├── shiny/       ← application Shiny
└── outputs/     ← figures et tableaux
```

## Analyses réalisées
- Statistiques descriptives (psych)
- Fiabilité (alpha de Cronbach)
- Tests de normalité (Shapiro-Wilk, Anderson-Darling)
- Comparaisons par sexe (t-test de Welch, Cohen's d)
- Corrélations de Pearson + heatmap
- Régression linéaire multiple

## Dashboard Shiny
[Voir le dashboard en ligne →](https://statracing.shinyapps.io/anxiety_football/)
