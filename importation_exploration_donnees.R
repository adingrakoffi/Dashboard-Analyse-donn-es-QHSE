#===================================================================
#Importation et Exploration des Donnees
#===================================================================

#1 Importation du fichier Excel

#2. Définir le chemin du fichier (les '\' ont été remplacés par des '/')
chemin <- "C:/Users/HP/Downloads/DOC JM/DOCUMENT/AUTRES/FORMATION 2026/FORMATION/FORMATION_R_SPSS_STATA/Formation R/Projets/Projet QHSE/donnee/Base_De_Donnees_QHSE_v1.xlsx"

#3. Importer la base de données
# Par défaut, read_excel importe la première feuille (onglet) du fichier
df_qhse <- read_excel(chemin)

#4. Visualiser les premières lignes pour vérifier l'importation
head(df_qhse)
# Afficher la structure
glimpse(df_qhse)

#=====================================================================
#Exploration initiale des donnees
#=====================================================================

# Dimensions du dataset
cat("Lignes :", nrow(df_qhse), "\nColonnes :", ncol(df_qhse), "\n")
# -> 1000 lignes x 16 colonnes

# Noms des colonnes
names(df_qhse)

# Premieres lignes
head(df_qhse, 5)

# Statistiques descriptives
summary(df_qhse)

# Verifier les valeurs manquantes
colSums(is.na(df_qhse))
# -> Tracabilite EUDR a des NA (normal : colonne optionnelle)

# Valeurs uniques des variables categoriques
unique(df_qhse$Mois)
unique(df_qhse$`Site / Zone`)

#==================================================================

# Étape finale : Sauvegarde du data frame pour l'étape de nettoyage
# Remplacez 'mon_df_explore' par le nom de votre variable
saveRDS(df_qhse, file = "donnees_importees.rds")

print("Étape d'importation et d'exploration terminée. Données sauvegardées.")















