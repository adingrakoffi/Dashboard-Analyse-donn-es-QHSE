#==============================================================
# Chargement des ressources et des indicateurs calculés
#==============================================================
library(tidyverse)

# Chargement de l'environnement contenant kpis_globaux, kpis_mensuel, kpis_site
load("kpis_calcules.RData")

# FORCE STANDARDISATION CASSE (Sécurité additionnelle pour le format long)
# On s'assure que toutes les colonnes des tables chargées sont bien en minuscules
colnames(kpis_mensuel) <- tolower(colnames(kpis_mensuel))
colnames(kpis_site)    <- tolower(colnames(kpis_site))

#==============================================================
# VISUEL 1 : Sécurité - Accidents vs Presque-Accidents
#==============================================================

# Détection dynamique des colonnes pour éviter tout plantage (accidents vs total_acc)
data_acc_long <- kpis_mensuel %>%
  # On sélectionne 'mois' et on cherche les colonnes contenant 'acc' ou 'near' ou 'miss'
  select(mois, 
         contains("acc"), 
         contains("near"), 
         contains("miss")) %>%
  # On ne garde que les deux colonnes de volumétrie pour le pivot
  select(mois, 1, 2) %>% 
  pivot_longer(
    cols      = -mois,
    names_to  = "Type",
    values_to = "Nombre"
  ) %>%
  mutate(Type = ifelse(str_detect(Type, "near|miss"), "Presque-Accidents", "Accidents"))

ggplot(data_acc_long, aes(x = mois, y = Nombre, fill = Type)) +
  geom_col(position = "dodge", alpha = 0.85, width = 0.7) +
  geom_text(aes(label = Nombre), position = position_dodge(width = 0.7), vjust = -0.4, size = 3) +
  scale_fill_manual(values = c("Accidents" = "#ef4444", "Presque-Accidents" = "#f59e0b")) +
  labs(
    title    = "Accidents et Presque-Accidents par Mois",
    subtitle = "Suivi de la Pyramide de Heinrich (Période : Janvier - Juillet 2026)",
    x        = "Mois", 
    y        = "Nombre d'événements",
    fill     = "Type d'événement",
    caption  = "Source : Base Performance QHSE 2026"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#1A3A6E"),
    legend.position = "bottom"
  )

#=================================================================
# VISUEL 2 : Qualité & Performance - Suivi des Conformités vs Cible
#=================================================================

data_conf <- kpis_mensuel %>%
  select(mois, contains("epi"), contains("prod")) %>%
  pivot_longer(
    cols      = -mois,
    names_to  = "Indicateur", 
    values_to = "Pct"
  ) %>%
  mutate(Indicateur = ifelse(str_detect(Indicateur, "epi"), "Moyenne EPI", "Moyenne Production"))

ggplot(data_conf, aes(x = mois, y = Pct, color = Indicateur, group = Indicateur)) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3) +
  geom_hline(yintercept = 95, linetype = "dashed", color = "#ef4444", linewidth = 0.8) +
  annotate("text", x = 1.2, y = 95.5, label = "Objectif Cible : 95%", color = "#ef4444", fontface = "bold", size = 3.5, hjust = 0) +
  scale_y_continuous(limits = c(85, 100), labels = function(x) paste0(x, "%")) +
  scale_color_manual(values = c("Moyenne EPI" = "#00c2ff", "Moyenne Production" = "#00e5a0")) +
  labs(
    title    = "Taux de Conformité EPI et Production (%)",
    subtitle = "Évaluation mensuelle vis-à-vis du seuil de tolérance de 95%",
    x        = NULL, 
    y        = "Taux de Conformité", 
    color    = "Indicateurs"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#1A3A6E"),
    legend.position = "bottom"
  )

#===============================================================
# VISUEL 3 : Audit & ISO 9001 - Non-Conformités par Site
#===============================================================

# Sélection dynamique de la colonne non-conformité (nc)
target_nc_col <- colnames(kpis_site)[str_detect(colnames(kpis_site), "nc|non_conf")]
site_col      <- colnames(kpis_site)[str_detect(colnames(kpis_site), "site|zone")]

ggplot(kpis_site, aes(x = reorder(!!sym(site_col), !!sym(target_nc_col)), y = !!sym(target_nc_col), fill = !!sym(target_nc_col))) +
  geom_col(alpha = 0.85, width = 0.65) +
  geom_text(aes(label = !!sym(target_nc_col)), hjust = -0.3, size = 3.5, fontface = "bold") +
  coord_flip() +
  scale_fill_gradient(low = "#00e5a0", high = "#ef4444") +
  labs(
    title    = "Répartition des Non-Conformités ISO 9001 par Site",
    subtitle = "Cumul sur la période d'analyse 2026",
    x        = NULL, 
    y        = "Nombre total de Non-Conformités"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#1A3A6E"),
    legend.position = "none"
  )

#=============================================================
# VISUEL 4 : Environnement - Évolution ISO 14001
#=============================================================

target_ie_col <- colnames(kpis_mensuel)[str_detect(colnames(kpis_mensuel), "ie|incident")]

ggplot(kpis_mensuel, aes(x = mois, y = !!sym(target_ie_col))) +
  geom_col(fill = "#8b5cf6", alpha = 0.8, width = 0.6) +
  geom_text(aes(label = !!sym(target_ie_col)), vjust = -0.5, size = 3.5, fontface = "bold", color = "#1A3A6E") +
  labs(
    title    = "Fréquence des Incidents Environnementaux (ISO 14001)",
    subtitle = "Suivi mensuel consolidé sur l'ensemble des sites",
    x        = NULL, 
    y        = "Nombre d'incidents déclarés"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#1A3A6E")
  )