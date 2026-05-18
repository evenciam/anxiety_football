library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(DT)
library(psych)


df <- readRDS("df_clean.rds")
# ══════════════════════════════════════════════════════
# UI
# ══════════════════════════════════════════════════════
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "Anxiety_football"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Profil général",    tabName = "profil",     icon = icon("users")),
      menuItem("Distributions",     tabName = "distrib",    icon = icon("chart-bar")),
      menuItem("Corrélations",      tabName = "corr",       icon = icon("project-diagram")),
      menuItem("Comparaisons",      tabName = "compare",    icon = icon("balance-scale")),
      menuItem("Prédiction",        tabName = "predict",    icon = icon("magic")),
      menuItem("Données brutes",    tabName = "data",       icon = icon("table"))
    ),
    hr(),
    # Filtres globaux
    checkboxGroupInput("filtre_sexe", "Sexe :",
                       choices  = levels(df$sexe),
                       selected = levels(df$sexe)
    ),
    sliderInput("filtre_age", "Tranche d'âge :",
                min = floor(min(df$age, na.rm = TRUE)),
                max = ceiling(max(df$age, na.rm = TRUE)),
                value = c(floor(min(df$age, na.rm = TRUE)),
                          ceiling(max(df$age, na.rm = TRUE)))
    ),
    selectInput("filtre_anxiete", "Niveau d'anxiété :",
                choices  = c("Tous", levels(df$groupe_anxiete)),
                selected = "Tous"
    )
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper { background-color: #f5f6fa; }
      .box { border-radius: 8px; }
    "))),
    
    tabItems(
      
      # ── Onglet 1 : Profil général ──────────────────────────────
      tabItem(tabName = "profil",
              fluidRow(
                valueBoxOutput("n_total"),
                valueBoxOutput("score_moyen"),
                valueBoxOutput("pct_eleve")
              ),
              fluidRow(
                box(title = "Distribution du score global", width = 6,
                    plotlyOutput("histo_global")),
                box(title = "Répartition par niveau d'anxiété", width = 6,
                    plotlyOutput("pie_anxiete"))
              ),
              fluidRow(
                box(title = "Profil moyen des dimensions CSAI-2", width = 12,
                    plotlyOutput("radar_dimensions"))
              )
      ),
      
      # ── Onglet 2 : Distributions ──────────────────────────────
      tabItem(tabName = "distrib",
              fluidRow(
                box(title = "Options", width = 3,
                    selectInput("var_distrib", "Variable :",
                                choices = c(
                                  "Anxiété cognitive"  = "anxiete_cognitive",
                                  "Anxiété somatique"  = "anxiete_somatique",
                                  "Confiance en soi"   = "confiance_soi",
                                  "Score global (0-10)"= "score_global"
                                )
                    ),
                    checkboxInput("show_normal", "Courbe normale théorique", value = TRUE)
                ),
                box(title = "Distribution", width = 9,
                    plotlyOutput("histo_var"))
              ),
              fluidRow(
                box(title = "Boxplot par sexe", width = 6, plotlyOutput("box_sexe")),
                box(title = "Violin plot par niveau", width = 6, plotlyOutput("violin_niveau"))
              )
      ),
      
      # ── Onglet 3 : Corrélations ──────────────────────────────
      tabItem(tabName = "corr",
              fluidRow(
                box(title = "Heatmap de corrélation", width = 8,
                    plotlyOutput("heatmap_corr", height = "450px")),
                box(title = "Interprétation", width = 4,
                    h4("Guide de lecture"),
                    p("Corrélation de Pearson :"),
                    tags$ul(
                      tags$li("r > 0.7 : forte positive"),
                      tags$li("r 0.3–0.7 : modérée"),
                      tags$li("r < 0.3 : faible"),
                      tags$li("* p < 0.05, ** p < 0.01")
                    ),
                    hr(),
                    verbatimTextOutput("cor_table")
                )
              ),
              fluidRow(
                box(title = "Nuage de points interactif", width = 12,
                    column(3, selectInput("scatter_x", "Axe X :",
                                          choices = c("Âge" = "age", "Expérience" = "experience_annees",
                                                      "Anxiété cognitive" = "anxiete_cognitive",
                                                      "Anxiété somatique" = "anxiete_somatique",
                                                      "Confiance en soi"  = "confiance_soi"))),
                    column(3, selectInput("scatter_y", "Axe Y :",
                                          choices = c("Score global" = "score_global",
                                                      "Anxiété cognitive" = "anxiete_cognitive",
                                                      "Anxiété somatique" = "anxiete_somatique"),
                                          selected = "score_global")),
                    column(6, plotlyOutput("scatter_custom"))
                )
              )
      ),
      
      # ── Onglet 4 : Comparaisons ──────────────────────────────
      tabItem(tabName = "compare",
              fluidRow(
                box(title = "Tests statistiques — Comparaison par sexe", width = 12,
                    tableOutput("tests_sexe"))
              ),
              fluidRow(
                box(title = "Scores moyens par dimension", width = 6,
                    plotlyOutput("bar_dimensions")),
                box(title = "Distribution par niveau d'anxiété", width = 6,
                    plotlyOutput("bar_niveau_sexe"))
              )
      ),
      
      # ── Onglet 5 : Prédiction ────────────────────────────────
      tabItem(tabName = "predict",
              fluidRow(
                box(title = "Simulateur de profil", width = 4,
                    sliderInput("pred_cog",  "Anxiété cognitive (1–5) :",  1, 5, 3, 0.1),
                    sliderInput("pred_som",  "Anxiété somatique (1–5) :",  1, 5, 3, 0.1),
                    sliderInput("pred_conf", "Confiance en soi (1–5) :",   1, 5, 3, 0.1),
                    sliderInput("pred_age",  "Âge :", 16, 35, 22),
                    sliderInput("pred_exp",  "Années de pratique :", 1, 20, 5),
                    hr(),
                    h4("Score prédit :"),
                    verbatimTextOutput("score_predit"),
                    textOutput("interpretation_predit")
                ),
                box(title = "Modèle de régression — Résumé", width = 8,
                    verbatimTextOutput("resume_modele"))
              )
      ),
      
      # ── Onglet 6 : Données brutes ────────────────────────────
      tabItem(tabName = "data",
              fluidRow(
                box(title = "Tableau des données", width = 12,
                    DTOutput("tableau_donnees"))
              )
      )
    )
  )
)

# ══════════════════════════════════════════════════════
# SERVER
# ══════════════════════════════════════════════════════
server <- function(input, output, session) {
  
  # ── Données filtrées (réactif central) ──────────────
  df_filtre <- reactive({
    d <- df %>%
      filter(sexe %in% input$filtre_sexe,
             age  >= input$filtre_age[1],
             age  <= input$filtre_age[2])
    if (input$filtre_anxiete != "Tous")
      d <- filter(d, groupe_anxiete == input$filtre_anxiete)
    d
  })
  
  # ── Value boxes ──────────────────────────────────────
  output$n_total <- renderValueBox({
    valueBox(nrow(df_filtre()), "Joueurs,eues", icon = icon("users"), color = "blue")
  })
  output$score_moyen <- renderValueBox({
    valueBox(round(mean(df_filtre()$score_global, na.rm = TRUE), 1),
             "Score moyen /10", icon = icon("thermometer-half"), color = "orange")
  })
  output$pct_eleve <- renderValueBox({
    pct <- round(mean(df_filtre()$groupe_anxiete == "Élevée", na.rm = TRUE) * 100, 1)
    valueBox(paste0(pct, "%"), "Anxiété élevée", icon = icon("exclamation-triangle"), color = "red")
  })
  
  # ── Histogramme score global ─────────────────────────
  output$histo_global <- renderPlotly({
    p <- ggplot(df_filtre(), aes(x = score_global, fill = groupe_anxiete,
                                 text = paste("Score :", score_global))) +
      geom_histogram(binwidth = 1, color = "white", alpha = 0.9) +
      scale_fill_manual(values = c("Faible" = "#4DAF7C", "Modérée" = "#E6A817", "Élevée" = "#E05252")) +
      labs(x = "Score (0–10)", y = "Effectif", fill = "Niveau") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  # ── Pie chart ─────────────────────────────────────────
  output$pie_anxiete <- renderPlotly({
    d <- count(df_filtre(), groupe_anxiete) %>% drop_na()
    plot_ly(d, labels = ~groupe_anxiete, values = ~n, type = "pie",
            marker = list(colors = c("#4DAF7C", "#E6A817", "#E05252"))) %>%
      layout(showlegend = TRUE)
  })
  
  # ── Radar chart des dimensions ────────────────────────
  output$radar_dimensions <- renderPlotly({
    moyennes <- df_filtre() %>%
      summarise(across(c(anxiete_cognitive, anxiete_somatique, confiance_soi), mean, na.rm = TRUE))
    
    plot_ly(type = "scatterpolar", fill = "toself",
            r     = c(moyennes$anxiete_cognitive, moyennes$anxiete_somatique,
                      moyennes$confiance_soi, moyennes$anxiete_cognitive),
            theta = c("Anxiété cognitive", "Anxiété somatique", "Confiance en soi", "Anxiété cognitive"),
            mode  = "lines+markers") %>%
      layout(polar = list(radialaxis = list(range = c(1, 5))))
  })
  
  # ── Distribution variable choisie ────────────────────
  output$histo_var <- renderPlotly({
    var <- input$var_distrib
    p <- ggplot(df_filtre(), aes_string(x = var)) +
      geom_histogram(aes(y = ..density..), fill = "#4A6FA5", alpha = 0.7, bins = 15) +
      theme_minimal() +
      labs(x = var, y = "Densité")
    
    if (input$show_normal) {
      m <- mean(df_filtre()[[var]], na.rm = TRUE)
      s <- sd(df_filtre()[[var]], na.rm = TRUE)
      p <- p + stat_function(fun = dnorm, args = list(mean = m, sd = s),
                             color = "#E05252", linewidth = 1)
    }
    ggplotly(p)
  })
  
  # ── Boxplot par sexe ──────────────────────────────────
  output$box_sexe <- renderPlotly({
    d <- df_filtre() %>%
      pivot_longer(c(anxiete_cognitive, anxiete_somatique, confiance_soi),
                   names_to = "dim", values_to = "score")
    p <- ggplot(d, aes(x = dim, y = score, fill = sexe)) +
      geom_boxplot(alpha = 0.8) +
      theme_minimal() +
      labs(x = NULL, y = "Score (1–5)")
    ggplotly(p)
  })
  
  # ── Violin plot ───────────────────────────────────────
  output$violin_niveau <- renderPlotly({
    p <- ggplot(df_filtre(), aes(x = groupe_anxiete, y = score_global, fill = groupe_anxiete)) +
      geom_violin(alpha = 0.7) +
      geom_boxplot(width = 0.1, fill = "white") +
      scale_fill_manual(values = c("Faible" = "#4DAF7C", "Modérée" = "#E6A817", "Élevée" = "#E05252")) +
      theme_minimal() + theme(legend.position = "none") +
      labs(x = "Niveau", y = "Score global /10")
    ggplotly(p)
  })
  
  # ── Heatmap de corrélation ────────────────────────────
  output$heatmap_corr <- renderPlotly({
    vars <- df_filtre() %>%
      select(score_global, anxiete_cognitive, anxiete_somatique, confiance_soi,
             age, experience_annees) %>%
      drop_na()
    
    mat <- cor(vars, method = "pearson")
    noms <- c("Score global", "Anx. cognitive", "Anx. somatique",
              "Confiance", "Âge", "Expérience")
    
    plot_ly(z = mat, x = noms, y = noms, type = "heatmap",
            colorscale = list(c(0, "#E05252"), c(0.5, "#FFFFFF"), c(1, "#4A6FA5")),
            zmin = -1, zmax = 1) %>%
      layout(title = "")
  })
  
  # ── Nuage de points personnalisé ─────────────────────
  output$scatter_custom <- renderPlotly({
    p <- ggplot(df_filtre(), aes_string(x = input$scatter_x, y = input$scatter_y,
                                        color = "groupe_anxiete")) +
      geom_point(alpha = 0.7, size = 2.5) +
      geom_smooth(method = "lm", se = TRUE, color = "gray40") +
      scale_color_manual(values = c("Faible" = "#4DAF7C", "Modérée" = "#E6A817", "Élevée" = "#E05252")) +
      theme_minimal()
    ggplotly(p)
  })
  
  # ── Tests statistiques ────────────────────────────────
  output$tests_sexe <- renderTable({
    d <- df_filtre()
    vars <- c("anxiete_cognitive", "anxiete_somatique", "confiance_soi", "score_global")
    noms <- c("Anxiété cognitive", "Anxiété somatique", "Confiance en soi", "Score global")
    
    map2_dfr(vars, noms, function(v, n) {
      test <- tryCatch(t.test(d[[v]] ~ d$sexe), error = function(e) NULL)
      if (is.null(test)) return(NULL)
      tibble(
        Dimension = n,
        `Moy. femme` = round(mean(d[d$sexe == "femme", v][[1]], na.rm = TRUE), 2),
        `Moy. homme` = round(mean(d[d$sexe == "homme", v][[1]], na.rm = TRUE), 2),
        `t` = round(test$statistic, 3),
        `p-value` = round(test$p.value, 4),
        Significatif = if_else(test$p.value < 0.05, "✓ Oui", "Non")
      )
    })
  })
  
  # ── Modèle de régression ──────────────────────────────
  modele_reactif <- reactive({
    lm(score_global ~ anxiete_cognitive + anxiete_somatique + confiance_soi +
         age + experience_annees, data = df_filtre())
  })
  
  output$resume_modele <- renderPrint({
    summary(modele_reactif())
  })
  
  # ── Prédiction ────────────────────────────────────────
  output$score_predit <- renderPrint({
    nouveaux <- data.frame(
      anxiete_cognitive  = input$pred_cog,
      anxiete_somatique  = input$pred_som,
      confiance_soi      = input$pred_conf,
      age                = input$pred_age,
      experience_annees  = input$pred_exp
    )
    pred <- predict(modele_reactif(), nouveaux, interval = "prediction")
    cat(sprintf("Score prédit : %.1f / 10\n", pred[1]))
    cat(sprintf("Intervalle [%.1f ; %.1f]\n", pred[2], pred[3]))
  })
  
  output$interpretation_predit <- renderText({
    nouveaux <- data.frame(
      anxiete_cognitive  = input$pred_cog,
      anxiete_somatique  = input$pred_som,
      confiance_soi      = input$pred_conf,
      age                = input$pred_age,
      experience_annees  = input$pred_exp
    )
    pred <- predict(modele_reactif(), nouveaux)[1]
    if (pred <= 3) "Profil : anxiété faible"
    else if (pred <= 6) "Profil : anxiété modérée"
    else "Profil : anxiété élevée — attention recommandée"
  })
  
  # ── Tableau de données ────────────────────────────────
  output$tableau_donnees <- renderDT({
    df_filtre() %>%
      select(id, sexe, age, experience_annees, score_global,
             anxiete_cognitive, anxiete_somatique, confiance_soi, groupe_anxiete) %>%
      mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
      datatable(filter = "top", options = list(pageLength = 15, scrollX = TRUE))
  })
  
  output$cor_table <- renderPrint({
    d <- df_filtre() %>% select(score_global, anxiete_cognitive, anxiete_somatique, confiance_soi)
    cor(d, use = "pairwise.complete.obs") %>% round(3)
  })
  
  output$bar_dimensions <- renderPlotly({
    d <- df_filtre() %>%
      summarise(across(
        c(anxiete_cognitive, anxiete_somatique, confiance_soi),
        ~ mean(.x, na.rm = TRUE)
      )) %>%
      pivot_longer(
        everything(),
        names_to = "dim",
        values_to = "moy"
      ) %>%
      mutate(
        dim = dplyr::recode(
          dim,
          "anxiete_cognitive" = "Anx. cognitive",
          "anxiete_somatique" = "Anx. somatique",
          "confiance_soi"     = "Confiance"
        )
      )
    
    plot_ly(
      d,
      x = ~dim,
      y = ~moy,
      type = "bar",
      marker = list(color = c("#4A6FA5", "#E6A817", "#4DAF7C"))
    ) %>%
      layout(
        yaxis = list(range = c(0, 5)),
        xaxis = list(title = "")
      )
  })
  
  output$bar_niveau_sexe <- renderPlotly({
    d <- df_filtre() %>% count(sexe, groupe_anxiete) %>% drop_na()
    plot_ly(d, x = ~groupe_anxiete, y = ~n, color = ~sexe, type = "bar") %>%
      layout(barmode = "group")
  })
}

# ── Lancement ──────────────────────────────────────────────────
shinyApp(ui = ui, server = server)