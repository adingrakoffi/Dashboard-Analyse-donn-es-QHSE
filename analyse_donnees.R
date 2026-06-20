#==============================================================
# Chargement des ressources et des données propres
#==============================================================
library(tidyverse)

# Chargement du fichier généré par l'étape de nettoyage
df_qhse <- readRDS("donnees_nettoyees.rds")

# =============================================================
# 1. CALCUL DES KPIs GLOBAUX (Pour les cartes du Dashboard)
# =============================================================

kpis_globaux <- df_qhse %>%
  summarise(
    # --- SÉCURITÉ ---
    Total_Heures      = sum(heures_travaillees, na.rm = TRUE),
    Total_Accidents   = sum(nb_accident, na.rm = TRUE),
    Total_Presque_Acc = sum(presque_accidents, na.rm = TRUE),
    TF                = (Total_Accidents / Total_Heures) * 1e6,
    Moy_Conf_EPI      = mean(conformite_epi_percent, na.rm = TRUE),
    
    # --- QUALITÉ & CONFORMITÉ ---
    Total_NC_ISO9001  = sum(non_conformites_iso_9001, na.rm = TRUE),
    Moy_Conf_Prod     = mean(conformite_prod_percent, na.rm = TRUE),
    Moy_EUDR          = mean(tracabilite_eudr_percent, na.rm = TRUE),
    
    # --- ENVIRONNEMENT ---
    Total_Incidents   = sum(incidents_env_iso_14001, na.rm = TRUE),
    Total_Dechets     = sum(dechets_recycles_t, na.rm = TRUE),
    Total_Eau         = sum(conso_eau_m3, na.rm = TRUE)
  )

print("--- KPIs GLOBAUX ---")
print(kpis_globaux)

#===================================================================
# 2. KPIs PAR MOIS (Pour les graphiques de tendances)
#===================================================================

kpis_mensuel <- df_qhse %>%
  group_by(mois) %>%
  summarise(
    Total_Acc       = sum(nb_accident, na.rm = TRUE),
    Total_NearMiss  = sum(presque_accidents, na.rm = TRUE),
    Total_Heures    = sum(heures_travaillees, na.rm = TRUE),
    TF              = (Total_Acc / Total_Heures) * 1e6,
    Moy_EPI         = mean(conformite_epi_percent, na.rm = TRUE),
    Moy_Prod        = mean(conformite_prod_percent, na.rm = TRUE),
    Total_NC        = sum(non_conformites_iso_9001, na.rm = TRUE),
    Total_IE        = sum(incidents_env_iso_14001, na.rm = TRUE),
    Total_Dechets   = sum(dechets_recycles_t, na.rm = TRUE)
  ) %>%
  arrange(mois) # Ordre chronologique automatique grâce au facteur ordonné

print("--- KPIs MENSUELS ---")
print(kpis_mensuel)

#================================================================
# 3. KPIs PAR SITE (Pour le ciblage des plans d'actions)
#================================================================

kpis_site <- df_qhse %>%
  group_by(site_zone) %>%
  summarise(
    Total_Acc     = sum(nb_accident, na.rm = TRUE),
    Total_Heures  = sum(heures_travaillees, na.rm = TRUE),
    TF            = (Total_Acc / Total_Heures) * 1e6,
    Moy_EPI       = mean(conformite_epi_percent, na.rm = TRUE),
    Moy_Prod      = mean(conformite_prod_percent, na.rm = TRUE),
    Total_NC      = sum(non_conformites_iso_9001, na.rm = TRUE),
    Total_IE      = sum(incidents_env_iso_14001, na.rm = TRUE),
    Moy_EUDR      = mean(tracabilite_eudr_percent, na.rm = TRUE) # Utile pour vos rapports d'audit EUDR
  ) %>%
  arrange(desc(TF)) # Tri par niveau de risque sécurité décroissant

print("--- KPIs PAR SITE ---")
kpis_site %>%
  mutate(
    TF = round(TF, 1), 
    Moy_EPI = round(Moy_EPI, 1),
    Moy_Prod = round(Moy_Prod, 1),
    Moy_EUDR = round(Moy_EUDR, 1)
  ) %>%
  print()

#==================================================================
# Sauvegarde des résultats pour la page de Visualisation (Shiny ou RMarkdown)
#==================================================================
save(kpis_globaux, kpis_mensuel, kpis_site, file = "kpis_calcules.RData")
print("Calcul des KPIs terminé. Fichier 'kpis_calcules.RData' sauvegardé.")