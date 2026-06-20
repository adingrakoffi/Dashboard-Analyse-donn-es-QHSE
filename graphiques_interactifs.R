#==============================================================
# Chargement des ressources et des données calculées
#==============================================================
library(tidyverse)
library(plotly)

# 1. Chargement de l'environnement de calcul
load("kpis_calcules.RData")

# 2. Sécurité de standardisation de la casse (Identique à la page graphs)
colnames(kpis_mensuel) <- tolower(colnames(kpis_mensuel))
colnames(kpis_site)    <- tolower(colnames(kpis_site))

#==============================================================
# INTERACTIF 1 : Sécurité - Accidents vs Presque-Accidents (Plotly)
#==============================================================

# Reprise de la préparation robuste au format long
data_acc_long <- kpis_mensuel %>%
  select(mois, contains("acc"), contains("near"), contains("miss")) %>%
  select(mois, 1, 2) %>% 
  pivot_longer(
    cols      = -mois,
    names_to  = "Type",
    values_to = "Nombre"
  ) %>%
  mutate(Type = ifelse(str_detect(Type, "near|miss"), "Presque-Accidents", "Accidents"))

# Création du graphique de base ggplot avec l'argument d'infobulle (text)
g_acc <- ggplot(data_acc_long, 
                aes(x = mois, y = Nombre, fill = Type, 
                    text = paste0("<b>Mois :</b> ", mois,
                                  "<br><b>Type :</b> ", Type,
                                  "<br><b>Quantité :</b> ", Nombre))) +
  geom_col(position = "dodge", alpha = 0.85) +
  scale_fill_manual(values = c("Accidents" = "#ef4444", "Presque-Accidents" = "#f59e0b")) +
  labs(
    title = "Évolution Mensuelle des Accidents et Presque-Accidents",
    x     = "Mois", 
    y     = "Nombre"
  ) +
  theme_minimal()

# Conversion en graphique interactif plotly
p_acc_interactif <- ggplotly(g_acc, tooltip = "text")
p_acc_interactif

#====================================================================
# INTERACTIF 2 : Radar de Performance Comparatif des Sites / Zones
#====================================================================

# Détection automatique du nom de la colonne du site
site_col <- colnames(kpis_site)[str_detect(colnames(kpis_site), "site|zone")]
sites    <- kpis_site[[site_col]]

# Définition des axes de performance QHSE pour le radar
categories <- c("Conformité EPI (%)", "Qualité Prod (%)", "Sécurité (Sans Acc.)", "Traçabilité EUDR (%)")

# CORRECTION : Ajout de mode = "lines+markers" pour tracer les lignes et les points
fig_radar <- plot_ly(type = "scatterpolar", mode = "lines+markers", fill = "toself")

# Boucle dynamique pour tracer chaque site sur le radar
for (i in seq_along(sites)) {
  # Extraction de la ligne propre au site courant
  d <- kpis_site[i, ]
  
  # Récupération dynamique et sécurisée des KPIs du site
  val_epi  <- ifelse("moy_epi" %in% colnames(d), d$moy_epi, 0)
  val_prod <- ifelse("moy_prod" %in% colnames(d), d$moy_prod, 0)
  
  # Indicateur de sécurité inverse : 100% s'il n'y a aucun accident, baisse si accidents présents
  val_acc  <- ifelse("total_acc" %in% colnames(d), max(0, 100 - (d$total_acc * 20)), 100)
  
  # Intégration de la vraie moyenne EUDR nettoyée précédemment
  val_eudr <- ifelse("moy_eudr" %in% colnames(d) && !is.na(d$moy_eudr), d$moy_eudr, 0)
  
  # Agrégation des scores pour le tracé du site courant
  scores <- c(val_epi, val_prod, val_acc, val_eudr)
  
  # Ajout de la trace du site au graphique
  fig_radar <- add_trace(
    fig_radar,
    r     = scores,
    theta = categories,
    name  = sites[i]
  )
}

# Configuration finale du design du graphique radar
fig_radar <- layout(
  fig_radar,
  title = list(text = "<b>Analyse Comparative Inter-Sites (Profil QHSE & EUDR)</b>", y = 0.95),
  polar = list(
    radialaxis = list(visible = TRUE, range = c(0, 100))
  ),
  legend = list(orientation = "h", x = 0.1, y = -0.1)
)

# Affichage du Radar interactif sans avertissement
fig_radar