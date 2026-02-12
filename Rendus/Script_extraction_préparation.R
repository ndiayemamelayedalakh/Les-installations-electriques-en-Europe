# ---------------------------------------------------------------------------- #
# Contexte : Analyse exploratoire de la production d'électricité au sein de 
#            l'Union Européenne
# Auteurs : Ndiaye Mame Laye; Lom Mamadou Hamady; Dabo Abdou khadre; Oseni Morade
# Date : 02/10/2025
# Source des données : https://energy.ec.europa.eu/data-and-analysis/eu-energy-statistical-pocketbook-and-country-datasheets_en
# ---------------------------------------------------------------------------- #


# ------------------------------- PHASE 1 ------------------------------------ #

#------------------- Extraire et préparation de manière automatisée les données ------------- #

# Étape 1 : Extraire les années 

annee = readxl::read_excel(path = "../Data/Energy statistical country datasheets 2025-08 for web.xlsx",
                           sheet = 2,
                           range = "D8:AH8",
                           col_names = FALSE) |> 
  unlist() |> 
  as.character()

# Étape 2 : Boucle sur les feuilles 3 à 29 poue extrait les données
list_data = list()

for (x in 3:29) {
  # lire les pays
  pays = readxl::read_excel(path = "../Data/Energy statistical country datasheets 2025-08 for web.xlsx",
                            sheet = x,
                            range = "D5",
                            col_names = FALSE) |> 
    unlist() |> 
    as.character()
  
  # Lire le tableau principal
  data = readxl::read_excel(path = "../Data/Energy statistical country datasheets 2025-08 for web.xlsx",
                               sheet = x,
                               range = "C286:AH294",
                               col_names = c("Type", annee)) |> 
    tidyr::pivot_longer(cols = -Type,
                        names_to = "Year",
                        values_to = "Power") |> 
    dplyr::mutate(Country = pays,
                  Country = as.factor(Country),
                  Type = as.factor(Type),
                  Year = as.integer(Year),
                  Power = as.numeric(Power)) |> 
    dplyr::select(Year, Country, Type, Power)
  
  # Stocker
  list_data[[as.character(x)]] = data
}

# Étape 3 : Fusionner toutes les feuilles
dataset = dplyr::bind_rows(list_data)

str(dataset)

summary(dataset)

# sauvegarde des données dans un fichier RDS :

saveRDS(dataset, file = "../Data/dataset.rds")

# Vérification de la sauvegarde

#data_verif = readRDS("../Data/dataset.rds")

#summary(data_verif)

