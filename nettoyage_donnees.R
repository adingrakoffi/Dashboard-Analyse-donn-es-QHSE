#==============================================================
# Chargement des ressources et des données
#==============================================================
library(tidyverse) 
library(janitor)   

df_qhse <- readRDS("donnees_importees.rds")

#==============================================================
# Standardisation automatique des noms de colonnes
#==============================================================
df_qhse <- df_qhse %>% clean_names()

# AJUSTEMENT MANUEL : Si janitor a mis un "s" à "nb_accidents", on harmonise ici
if("nb_accidents" %in% colnames(df_qhse)) {
  df_qhse <- df_qhse %>% rename(nb_accident = nb_accidents)
}

#==============================================================
# Nettoyage, Typage et Sécurisation des Formats
#==============================================================
df_qhse <- df_qhse %>%
  mutate(
    # A. Conversion de la date
    date = lubridate::dmy(date),
    
    # B. Nettoyage et conversion numérique
    nb_accident               = as.numeric(str_replace_all(as.character(nb_accident), ",", ".")),
    heures_travaillees        = as.numeric(str_replace_all(as.character(heures_travaillees), ",", ".")),
    presque_accidents         = as.numeric(str_replace_all(as.character(presque_accidents), ",", ".")),
    conformite_epi_percent    = as.numeric(str_replace_all(as.character(conformite_epi_percent), ",", ".")),
    non_conformites_iso_9001  = as.integer(str_replace_all(as.character(non_conformites_iso_9001), ",", ".")),
    incidents_env_iso_14001   = as.integer(str_replace_all(as.character(incidents_env_iso_14001), ",", ".")),
    
    # C. Gestion spécifique de la Traçabilité EUDR
    tracabilite_eudr_percent = ifelse(tracabilite_eudr_percent == "N/A", NA, tracabilite_eudr_percent),
    tracabilite_eudr_percent = as.numeric(str_replace_all(as.character(tracabilite_eudr_percent), ",", ".")),
    eudr_applicable          = !is.na(tracabilite_eudr_percent),
    
    # D. Standardisation du Mois
    mois = stringr::str_to_title(mois),
    mois = factor(mois, levels = c(
      "Janvier", "Février", "Mars", "Avril", "Mai", "Juin", 
      "Juillet", "Août", "Septembre", "Octobre", "Novembre", "Décembre"
    ), ordered = TRUE)
  )

#==============================================================
# Création des Indicateurs QHSE Dérivés
#==============================================================
df_qhse <- df_qhse %>%
  mutate(
    taux_frequence = ifelse(heures_travaillees > 0, (nb_accident * 1e6) / heures_travaillees, 0),
    ratio_near_miss = ifelse(nb_accident > 0, presque_accidents / nb_accident, NA_real_),
    jour_accidente = ifelse(nb_accident > 0, "Oui", "Non"),
    ecart_epi = conformite_epi_percent - 95,
    annee    = lubridate::year(date),
    num_mois = lubridate::month(date)
  )

#==============================================================
# Sauvegarde pour la page "calcul_KPI"
#==============================================================
saveRDS(df_qhse, file = "donnees_nettoyees.rds")
print("Étape de nettoyage terminée avec succès ! Données prêtes.")