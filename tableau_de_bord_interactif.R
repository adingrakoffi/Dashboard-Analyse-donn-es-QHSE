# ==============================================================
# Fichier : app.R - Tableau de Bord Interactif Shiny QHSE 2026
# ==============================================================

library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(tidyverse)

# CHARGEMENT INITIAL DES DONNÉES NETTOYÉES
# Nécessaire avant le bloc UI pour initialiser les filtres dynamiques
if (file.exists("donnees_nettoyees.rds")) {
  df_qhse <- readRDS("donnees_nettoyees.rds")
} else {
  stop("Le fichier 'donnees_nettoyees.rds' est introuvable. Veuillez exécuter le script de nettoyage d'abord.")
}

# ============================================
# UI : Interface Utilisateur
# ============================================
ui <- dashboardPage(
  dashboardHeader(title = "Tableau de Bord QHSE 2026"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Vue Générale",     tabName = "general", icon = icon("dashboard")),
      menuItem("Données Brutes",   tabName = "data",    icon = icon("table"))
    ),
    
    hr(), # Ligne de séparation visuelle
    
    # Filtres globaux (Mise en conformité des noms de colonnes)
    selectInput("sel_mois", "Filtrer par Mois :",
                choices = c("Tous" = "", levels(df_qhse$mois))),
    selectInput("sel_site", "Filtrer par Site / Zone :",
                choices = c("Tous" = "", unique(df_qhse$site_zone)))
  ),
  
  dashboardBody(
    tabItems(
      # Onglet Principal : Vue Générale
      tabItem("general",
              fluidRow(
                valueBoxOutput("box_heures", width = 4),
                valueBoxOutput("box_tf",     width = 4),
                valueBoxOutput("box_epi",    width = 4)
              ),
              fluidRow(
                box(title = "Évolution Mensuelle des Accidents", status = "primary", 
                    solidHeader = TRUE, plotlyOutput("plot_acc_mensuel"), width = 6),
                box(title = "Tendances des Conformités (%)", status = "success", 
                    solidHeader = TRUE, plotlyOutput("plot_conf_mensuel"), width = 6)
              )
      ),
      # Onglet Secondaire : Table des Données
      tabItem("data", 
              box(title = "Registre d'Analyse QHSE Consolidé", status = "warning", 
                  solidHeader = TRUE, DTOutput("table_data"), width = 12)
      )
    )
  )
)

# ============================================
# SERVER : Logique de traitement
# ============================================
server <- function(input, output, session) {
  
  # 1. Réactif : Filtrage dynamique de la base de données
  data_filtree <- reactive({
    df <- df_qhse
    if (input$sel_mois != "") df <- df %>% filter(mois == input$sel_mois)
    if (input$sel_site != "") df <- df %>% filter(site_zone == input$sel_site)
    df
  })
  
  # 2. Réactif : Calcul des indicateurs agrégés
  kpis <- reactive({
    d <- data_filtree()
    list(
      heures = sum(d$heures_travaillees, na.rm = TRUE),
      acc    = sum(d$nb_accident, na.rm = TRUE),
      epi    = mean(d$conformite_epi_percent, na.rm = TRUE),
      prod   = mean(d$conformite_prod_percent, na.rm = TRUE)
    )
  })
  
  # ============================================
  # RENDER : Indicateurs Flash (Value Boxes)
  # ============================================
  
  # Box Heures Travaillées
  output$box_heures <- renderValueBox({
    valueBox(
      value = format(kpis()$heures, big.mark = " "),
      subtitle = "Heures Travaillées", 
      icon = icon("clock"), 
      color = "blue"
    )
  })
  
  # Box Taux de Fréquence (TF) avec protection de division
  output$box_tf <- renderValueBox({
    tf <- if (kpis()$heures > 0) round((kpis()$acc / kpis()$heures) * 1e6, 1) else 0
    valueBox(
      value = tf, 
      subtitle = "Taux de Fréquence (TF)", 
      icon = icon("exclamation-triangle"),
      color = if (tf > 15) "red" else "yellow"
    )
  })
  
  # Box Conformité EPI (Cible managériale à 95%)
  output$box_epi <- renderValueBox({
    epi <- if (!is.na(kpis()$epi)) round(kpis()$epi, 1) else 0
    valueBox(
      value = paste0(epi, "%"), 
      subtitle = "Conformité EPI (Objectif: 95%)",
      icon = icon("check-circle"),
      color = if (epi >= 95) "green" else "orange"
    )
  })
  
  # ============================================
  # RENDER : Graphiques Interactifs (Plotly)
  # ============================================
  
  # Graphique 1 : Barre des accidents par mois
  output$plot_acc_mensuel <- renderPlotly({
    d_acc <- data_filtree() %>%
      group_by(mois) %>%
      summarise(total_accidents = sum(nb_accident, na.rm = TRUE))
    
    plot_ly(d_acc, x = ~mois, y = ~total_accidents, type = "bar",
            marker = list(color = "#ef4444")) %>%
      layout(xaxis = list(title = "Mois"), yaxis = list(title = "Nombre d'accidents"))
  })
  
  # Graphique 2 : Courbe de conformité EPI vs Production
  output$plot_conf_mensuel <- renderPlotly({
    d_conf <- data_filtree() %>%
      group_by(mois) %>%
      summarise(
        Moy_EPI  = mean(conformite_epi_percent, na.rm = TRUE),
        Moy_Prod = mean(conformite_prod_percent, na.rm = TRUE)
      )
    
    plot_ly(d_conf, x = ~mois) %>%
      add_lines(y = ~Moy_EPI, name = "Moyenne EPI", line = list(color = "#00c2ff", width = 3)) %>%
      add_lines(y = ~Moy_Prod, name = "Moyenne Production", line = list(color = "#00e5a0", width = 3)) %>%
      layout(yaxis = list(title = "Taux (%)", range = c(80, 100)), xaxis = list(title = "Mois"))
  })
  
  # ============================================
  # RENDER : Table de Données (DT)
  # ============================================
  output$table_data <- renderDT({
    datatable(
      data_filtree(),
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE, autoWidth = TRUE)
    )
  })
}

# Lancement de l'application Shiny
shinyApp(ui = ui, server = server)