#===========================================================================

#Installation et Chargement des Packages R

#===========================================================================

# Installation des packages necessaires (a executer une seule fois)
install.packages(c(
  "readxl",       # Lecture des fichiers Excel (.xlsx)
  "dplyr",        # Manipulation de donnees (filter, group_by, summarise...)
  "tidyr",        # Nettoyage et reshaping des donnees
  "ggplot2",      # Visualisation avancee (graphiques)
  "lubridate",    # Gestion des dates
  "scales",       # Formatage des axes (pourcentages, milliers)
  "plotly",       # Graphiques interactifs
  "DT",           # Tables interactives
  "shiny",        # Interface web interactive
  "shinydashboard",# Layout dashboard
  "knitr",        # Generation de rapports
  "flextable"     # Tables formatees dans les rapports
))

#============================================================================

# Chargement des librairies dans la session R
library(readxl)         # Lecture Excel
library(dplyr)          # Manipulation donnees
library(tidyr)          # Nettoyage donnees
library(ggplot2)        # Graphiques statiques
library(lubridate)      # Manipulation dates
library(scales)         # Formatage axes
library(plotly)         # Graphiques interactifs
library(DT)             # Tables HTML interactives
library(shiny)          # Application web
library(shinydashboard) # Layout dashboard Shiny


