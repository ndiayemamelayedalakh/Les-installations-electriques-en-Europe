# ==============================================================================
# ANALYSE EXPLORATOIRE DE LA PRODUCTION D'ÉLECTRICITÉ DANS L'UNION EUROPÉENNE
# ==============================================================================
# Contexte :
# Ce script réalise une analyse exploratoire complète de la production électrique
# au sein de l'Union Européenne sur la période 1990–2020. Il couvre :
#  - les énergies renouvelables, fossiles et nucléaires
#  - des analyses temporelles, comparatives et structurelles
#  - des visualisations avancées adaptées à un rendu académique
#
# Auteurs :
# Ndiaye Mame Laye
# Lom Mamadou Hamady
# Dabo Abdou Khadre
# Oseni Morade
#
# Date : 02/10/2025
#
# Source des données :
# Commission Européenne – EU Energy Statistical Pocketbook
# https://energy.ec.europa.eu/data-and-analysis/eu-energy-statistical-pocketbook-and-country-datasheets_en
# ==============================================================================


# ==============================================================================
# 1. IMPORTATION DES LIBRAIRIES
# ==============================================================================

# tidyverse :
# - dplyr : manipulation de données
# - ggplot2 : visualisation
# - tidyr : mise en forme (long ↔ large)
library(tidyverse, warn.conflicts = FALSE)

# treemapify :
# Permet de créer des treemaps modernes compatibles ggplot2
library(treemapify)

# scales :
# Formatage avancé des axes (espaces, pourcentages, grands nombres)
library(scales)


# ==============================================================================
# 2. LECTURE ET EXPLORATION DES DONNÉES
# ==============================================================================

# Chargement du jeu de données sauvegardé au format RDS
dataset <- readRDS(file = "dataset.RDS")

# Inspection de la structure :
# - types des variables
# - cohérence des colonnes (Country, Year, Type, Power)
str(dataset)


# ==============================================================================
# QUESTION 1 : TOP 10 DES PRODUCTEURS D'ÉNERGIES RENOUVELABLES EN 2020
# ==============================================================================

# Sélection des énergies renouvelables uniquement
# Exclusion des énergies fossiles, nucléaires et autres
# Restriction à l’année 2020
renouvelable <- dataset %>%
  filter(
    !(Type %in% c("Combustible Fuels", "Nuclear", "Other sources")),
    Year == 2020
  )

# Agrégation par pays :
# Calcul de la production totale renouvelable
Prod_total <- renouvelable %>%
  group_by(Country) %>%
  summarise(
    total_power = round(sum(Power, na.rm = TRUE))
  ) %>%
  arrange(desc(total_power))

# Sélection des 10 pays les plus producteurs
top10 <- Prod_total %>%
  slice_max(total_power, n = 10)

# Treemap :
# - surface ∝ production
# - couleur ∝ intensité de production
# - lecture immédiate des hiérarchies
ggplot(top10, aes(
  area = total_power,
  fill = total_power,
  label = paste0(Country, "\n", total_power, " MW")
)) +
  geom_treemap(colour = "white", size = 1) +
  geom_treemap_text(
    colour = "black",
    place = "centre",
    grow = FALSE,
    size = 10,
    fontface = "bold"
  ) +
  scale_fill_gradient(low = "#a8e6cf", high = "#056608") +
  theme_minimal() +
  theme_bw() +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.caption = element_text(
      hjust = c(0,1),
      face = "bold",
      colour = "purple"
    )
  ) +
  labs(
    title = "Top 10 des pays européens selon la production d'énergie\nrenouvelable individuelle en 2020",
    caption = c("BUT Science des Données - Lisieux","Auteur : Lom-Dabo-Oseni-Ndiaye")
  )


# ==============================================================================
# QUESTION 2 : PART DE L'ÉNERGIE ÉOLIENNE DANS LES RENOUVELABLES (2020)
# ==============================================================================

# Données restreintes à l'année 2020
donnees_2020 <- dataset %>% filter(Year == 2020)

# Définition explicite des énergies renouvelables
types_renouvelables <- c(
  "Wind", "Hydro", "Solar PV", "Geothermal",
  "Solar Thermal", "Tide, Wave and Ocean"
)

# Calcul de la production totale renouvelable par pays
total_renouvelable <- donnees_2020 %>%
  filter(Type %in% types_renouvelables) %>%
  group_by(Pays = Country) %>%
  summarise(
    energie_renouvelable = sum(Power, na.rm = TRUE)
  )

# Calcul de la production éolienne par pays
total_eolien <- donnees_2020 %>%
  filter(Type == "Wind") %>%
  group_by(Pays = Country) %>%
  summarise(
    energie_eolienne = sum(Power, na.rm = TRUE)
  )

# Calcul de la part (%) de l’éolien dans les renouvelables
part_eolienne <- total_eolien %>%
  left_join(total_renouvelable, by = "Pays") %>%
  mutate(
    part_eolienne = energie_eolienne / energie_renouvelable * 100
  ) %>%
  arrange(desc(part_eolienne)) %>%
  slice_head(n = 5) %>%
  mutate(
    color_group = ifelse(row_number() == 1, "Premier", "Autres")
  )

# Graphique en barres horizontales
ggplot(part_eolienne,
       aes(x = reorder(Pays, part_eolienne),
           y = part_eolienne,
           fill = color_group)) +
  geom_col(color = "black") +
  geom_text(
    aes(label = paste0(round(part_eolienne, 1), "%")),
    hjust = -0.2
  ) +
  coord_flip() +
  scale_fill_manual(values = c("Premier" = "red", "Autres" = "lightblue3")) +
  labs(
    title = "L’énergie éolienne au sein des renouvelables :\nles 5 leaders européens en 2020",
    x = "Pays",
    y = "Part de l'éolien (%)",
    caption = c("BUT Science des Données - Lisieux","Auteurs : Lom-Dabo-Oseni-Ndiaye")
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.caption = element_text(
      hjust = c(0,1),
      face = "bold",
      colour = "purple"
    )
  )


# ==============================================================================
# QUESTION 3 : TAUX D’ÉVOLUTION DES ÉNERGIES RENOUVELABLES PAR PAYS
# ==============================================================================

# Calcul de la production renouvelable annuelle par pays
renew <- dataset %>%
  filter(Type %in% types_renouvelables) %>%
  group_by(Country, Year) %>%
  summarise(
    renew_prod = sum(Power, na.rm = TRUE),
    .groups = "drop"
  )

# Calcul du taux de croissance global (première → dernière année)
renew_growth <- renew %>%
  group_by(Country) %>%
  summarise(
    prod_first = renew_prod[Year == min(Year)][1],
    prod_last  = renew_prod[Year == max(Year)][1],
    growth_rate = (prod_last - prod_first) / prod_first * 100,
    .groups = "drop"
  ) %>%
  filter(is.finite(growth_rate))

# Sélection des 10 pays à plus forte croissance
top10 <- renew_growth %>%
  arrange(desc(growth_rate)) %>%
  slice(1:10) %>%
  mutate(is_max = growth_rate == max(growth_rate))

# Visualisation
ggplot(top10, aes(x = reorder(Country, growth_rate),
                  y = growth_rate,
                  fill = is_max)) +
  geom_col(alpha = 0.8) +
  geom_text(
    aes(label = paste0(round(growth_rate, 1), "%")),
    hjust = -0.2
  ) +
  coord_flip() +
  scale_fill_manual(values = c("FALSE" = "steelblue", "TRUE" = "red")) +
  labs(
    title = "Top 10 des pays européens selon le taux d’évolution\nde la production renouvelable",
    x = "Pays",
    y = "Taux d'évolution (%)",
    caption = c("BUT Science des Données - Lisieux","Auteurs : Lom - Dabo - Oseni - Ndiaye")
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none",
    plot.caption = element_text(
      hjust = c(0,1),
      face = "bold",
      colour = "purple"
    )
  )
# =========================================================================
# QUESTION 4 : Comment a évolué la capacité électrique installée
# dans l’Union Européenne au cours du temps ?
# =========================================================================
# 1. Calculer la puissance totale par année
annee_global = dataset |> 
  group_by(Year) |> 
  summarise(TotalPower = sum(Power))

# 2. Vérifier les premières lignes pour s'assurer que la transformation est correcte
head(annee_global)

# Créer le graphique ggplot
ggplot(annee_global, aes(x = Year, y = TotalPower, color = TotalPower)) +
  geom_line(size = 1.3) +
  geom_point(size = 2) +
  scale_x_continuous(
    breaks = seq(min(annee_global$Year), max(annee_global$Year), by = 5)
  ) +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  scale_color_gradient(low = "skyblue", high = "darkblue") +
  labs(
    title = "Évolution de la capacité électrique installée dans l'Union Européenne", 
    x = "Année", 
    y = "Capacité installée (MW)",
    fill = "Légende",
    color = "Capacité installée (MW)",
    caption = c("BUT Science des Données - Lisieux", "Auteurs : Lom - Dabo - Oseni - Ndiaye")
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.caption = element_text(hjust = c(0,1),
                                face = "bold",
                                colour = c("purple", "purple"))
  )

# =========================================================================
# QUESTION 5 : Comment la production électrique de l’UE évolue-t-elle
# selon les différents types d’énergie au fil des décennies ?
# =========================================================================

# Création d’une variable décennie et agrégation par type d’énergie
Prod_globale <- dataset %>% 
  mutate(
    Decennie = paste0(floor(Year / 10) * 10)
  ) %>%                              # Transformation des années en décennies
  group_by(Decennie, Type) %>%       # Regroupement par décennie et type d’énergie
  summarise(
    power = round(sum(Power, na.rm = TRUE)),
    .groups = "drop"
  ) %>%                              # Somme de la production par groupe
  group_by(Decennie) %>% 
  arrange(desc(power), .by_group = TRUE) # Classement des types par importance

# Définition de l’ordre des types d’énergie (du plus faible au plus fort)
ordre_types <- c(
  "Solar Thermal",
  "Tide, Wave and Ocean",
  "Other Sources",
  "Geothermal",
  "Solar PV",
  "Wind",
  "Hydro",
  "Nuclear",
  "Combustible Fuels"
)

# Ajout de l’année centrale de chaque décennie
Prod_globale <- Prod_globale %>%
  mutate(
    Annee_Centre = case_when(
      Decennie == "1990" ~ 1990,
      Decennie == "2000" ~ 2000,
      Decennie == "2010" ~ 2010,
      Decennie == "2020" ~ 2020
    ),
    Type = factor(Type, levels = ordre_types)
  )                                  # Ordonnancement des types d’énergie

# Palette de couleurs personnalisée
palette_pastel_9 <- c(
  "#4F5858", "#7E8A8A", "#A6C5B8", "lightblue",
  "#95D9C3", "#A4F9C8", "blue4", "green4", "black"
)

# Représentation graphique de l’évolution par type d’énergie
ggplot(Prod_globale, aes(x = Annee_Centre, y = power, color = Type)) +
  geom_line(size = 1.2) +             # Courbes d’évolution par énergie
  geom_point(size = 2) +              # Points pour chaque décennie
  scale_color_manual(values = palette_pastel_9) +
  scale_x_continuous(
    breaks = c(1990, 2000, 2010, 2020)
  ) +
  labs(
    title = "Évolution de la production électrique (UE27) par type d'énergie",
    x = "Décennie",
    y = "Production (GWh)",
    color = "Type d'énergie",
    caption = c("BUT Science des Données - Lisieux","Auteurs : Lom - Dabo - Oseni - Ndiaye")
  ) +
  theme_minimal(base_size = 14)+
  theme(
    plot.title = element_text(hjust = 0.5,
                              face = "bold", 
                              size = 14),
    plot.caption = element_text(hjust = c(0,1),
                                     face = "bold",
                                     colour = "purple"
  ))

# =============================================================================
# QUESTION 6 : Quelle est l’évolution de la répartition de la production
# électrique entre énergies fossiles, nucléaires et renouvelables ?
# =============================================================================

# Regrouper les types d’énergie en grandes catégories
data6 <- dataset %>%
  mutate(
    Categorie = ifelse(
      Type == "Combustible Fuels", "Fossile",
      ifelse(
        Type == "Nuclear", "Nucleaire",
        ifelse(
          Type %in% c(
            "Hydro", "Wind", "Solar PV",
            "Solar Thermal", "Geothermal",
            "Tide, Wave and Ocean"
          ),
          "Renouvelable",
          "Autre"
        )
      )
    )
  )

# Calcul de la production totale et des parts relatives par année
dataset_UE <- data6 %>%
  group_by(Year, Categorie) %>%
  summarise(
    Power = sum(Power, na.rm = TRUE)
  ) %>%                              # Production totale par catégorie et par année
  ungroup() %>%
  group_by(Year) %>%
  mutate(
    Total = sum(Power),
    Power_pct = 100 * Power / Total
  ) %>%                              # Calcul des parts en pourcentage
  ungroup()

# Définition de l’ordre des catégories
dataset_UE$Categorie <- factor(
  dataset_UE$Categorie,
  levels = c("Fossile", "Nucleaire", "Renouvelable")
)

# Suppression des éventuelles catégories manquantes
dataset_UE_clean <- dataset_UE %>% 
  filter(!is.na(Categorie))

# Graphique en aires empilées
ggplot(
  dataset_UE_clean,
  aes(x = Year, y = Power_pct, fill = Categorie)
) +
  geom_area(color = "black", alpha = 0.8) +
  scale_fill_manual(values = c(
    "Fossile" = "#F54927",
    "Nucleaire" = "green4",
    "Renouvelable" = "#2780F5"
  )) +
  labs(
    title = "Évolution de la production électrique par type d'énergie dans l'UE",
    x = "Année",
    y = "Part de la production (%)",
    fill = "Type d'énergie",
    caption = c("BUT Science des Données - Lisieux","Auteurs : Lom - Dabo - Oseni - Ndiaye")
  ) +
  theme_minimal()+
  theme(
    plot.title = element_text(hjust = 0.5,
                              face = "bold", 
                              size = 14),
    plot.caption = element_text(hjust = c(0,1),
                                face = "bold",
                                colour = "purple"
    )
  )


# ==============================================================================
# QUESTION 7 : Existe-t-il une relation entre la production d’électricité
# renouvelable et la production d’électricité fossile ?
# ==============================================================================

##Q7-Vérification d'une existence d'association entre la production d’électricité par énergie
#renouvelable et la production d’énergie fossile

# Filtrer les données pour les énergies renouvelables
renewable_data <- dataset %>%
  filter(Type %in% c("Hydro", "Wind", "Solar PV", "Solar Thermal", "Geothermal", "Tide, Wave and Ocean"))

# Filtrer les données pour les énergies fossiles
fossil_data <- dataset %>%
  filter(Type %in% c("Combustible Fuels", "Nuclear", "Other Sources", "Other"))

# Calculer la production totale par pays et année pour les renouvelables et fossiles
renewable_prod <- renewable_data %>%
  group_by(Country, Year) %>%
  summarise(renewable_power = sum(Power, na.rm = TRUE), .groups = "drop")

fossil_prod <- fossil_data %>%
  group_by(Country, Year) %>%
  summarise(fossil_power = sum(Power, na.rm = TRUE), .groups = "drop")

# Fusionner les données de production renouvelable et fossile par pays et année
combined_data <- merge(renewable_prod, fossil_prod, by = c("Country", "Year"), all = TRUE)

# Remplacer les valeurs NA par 0 
combined_data[is.na(combined_data)] <- 0

#Nuage de dispersion et courbe de regréssion lissée
# Graphique simple
ggplot(combined_data, aes(x = fossil_power, y = renewable_power)) +
  geom_point(color = "blue", alpha = 0.7) +
  labs(
    title = "Production d'électricité: énergies renouvelables VS energies fossiles",
    x = "Production d'électricité fossile (MW)",
    y = "Production d'électricité renouvelable (MW)",
    caption = c("BUT Science des Données - Lisieux","Auteurs : Lom - Dabo - Oseni - Ndiaye")
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5,
                              face = "bold", 
                              size = 14),
    axis.text = element_text(size = 10),
    plot.caption = element_text(
      hjust = c(0,1),
      colour = "purple",
      size = 9,
      face = "bold"
    ))



# Graphique avec courbe lissée et droite des moindres carrées
ggplot(combined_data, aes(x = fossil_power, y = renewable_power)) +
  geom_point(color = "blue", alpha = 0.7) +
  geom_smooth(method = "loess", color = "red", se = FALSE, lwd = 1) +
  geom_smooth(method = "lm" ,
              color = "green4",
              se = FALSE)+
  labs(
    title = "Production d'électricité: énergies renouvelables VS energies fossiles",
    x = "Production d'électricité fossile (MW)",
    y = "Production d'électricité renouvelable (MW)",
    caption = c("BUT Science des Données - Lisieux","Auteurs : Lom - Dabo - Oseni - Ndiaye")
    
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5,
                              face = "bold", 
                              size = 14),
    axis.text = element_text(size = 10),
    legend.position = "none",
    plot.caption = element_text(
      hjust = c(0,1),
      colour = "purple",
      size = 9,
      face = "bold"
    ))

# Modélisation
model <- lm(renewable_power ~ fossil_power, data = combined_data)

# Affichage des coefficients
summary(model)


# ============================================================================
# QUESTION 8 : Quels sont les cinq plus grands pays producteurs
# d’électricité en Europe entre 1990 et 2020
# et comment leur capacité installée a-t-elle évolué ?
# ===========================================================================

# Étape 1 : Calculer la production totale d’électricité par pays
top5_countries <- dataset |> 
  group_by(Country) |>                     # Regroupement des données par pays
  summarise(TotalPower = sum(Power)) |>    # Somme de la puissance sur toute la période
  arrange(desc(TotalPower)) |>             # Tri décroissant selon la puissance totale
  slice_head(n = 5) |>                     # Sélection des 5 pays les plus producteurs
  pull(Country)                            # Extraction du nom des pays

# Étape 2 : Filtrer les données pour les 5 pays sélectionnés et la période 1990–2020
data_top5 <- dataset |> 
  filter(
    Country %in% top5_countries,           # Conservation uniquement des pays du top 5
    Year >= 1990, Year <= 2020              # Limitation de la période d’étude
  ) |> 
  group_by(Year, Country) |>               # Regroupement par année et par pays
  summarise(
    TotalPower = sum(Power, na.rm = TRUE)   # Calcul de la capacité installée annuelle
  ) |> 
  ungroup()                                # Suppression du regroupement

# Étape 3 : Visualiser l’évolution de la capacité installée
ggplot(data_top5, aes(x = Year, y = TotalPower, color = Country)) +
  geom_line(size = 1.2) +                  # Courbes d’évolution par pays
  geom_point(size = 1.5) +                 # Points pour chaque année
  scale_x_continuous(breaks = seq(1990, 2020, by = 5)) +  # Graduation tous les 5 ans
  scale_y_continuous(labels = label_number(big.mark = " ")) +  # Lisibilité des valeurs
  labs(
    title = "Évolution de la capacité électrique installée des 5 grands producteurs (1990–2020)",
    x = "Année",
    y = "Capacité installée (MW)",
    color = "Pays",
    caption = c("BUT Science des Données - Lisieux", "Auteurs : Lom - Dabo - Oseni - Ndiaye")
  ) +
  theme_bw()+  # Thème sobre pour un rendu académique
  theme(
    plot.title = element_text(hjust = 0.5,
                              face = "bold", 
                              size = 14),
    plot.caption = element_text(hjust = c(0,1),
                                face = "bold",
                                colour = "purple")
  )


# ======================================================================================
# QUESTION 9 : Comment évolue le taux de croissance annuel
# des énergies renouvelables dans l’UE entre 1990 et 2020 ?
# ======================================================================================

# Étape 1 : Sélectionner uniquement les sources d’énergie renouvelables
renouvelable1 <- dataset %>%
  filter(
    !(Type %in% c(
      "Combustible Fuels",
      "Nuclear",
      "Other sources"
    ))
  )                                        # Suppression des énergies non renouvelables

# Étape 2 : Calculer la production totale annuelle par pays
prod_EU_27 <- renouvelable1 %>%
  group_by(Country, Year) %>%              # Regroupement par pays et par année
  summarise(
    total = sum(Power, na.rm = TRUE),       # Production totale annuelle
    .groups = "drop"
  ) %>%
  arrange(Country, Year)                   # Tri chronologique par pays

# Étape 3 : Calculer le taux de croissance annuel
taux_croiss_EU27 <- prod_EU_27 |> 
  group_by(Country) |>                     # Calcul du taux par pays
  mutate(
    taux_croissance = round(
      ((total - lag(total)) / lag(total)) * 100,  # Formule du taux de croissance
      2
    )
  ) |> 
  ungroup()                                # Suppression du regroupement

# Étape 4 : Visualiser l’évolution du taux de croissance
ggplot(
  taux_croiss_EU27,
  aes(
    x = Year,
    y = taux_croissance,
    color = Country,
    group = Country
  )
) +
  geom_line(size = 0.8, alpha = 0.8) +     # Courbes de croissance
  facet_wrap(~ Country, scales = "free_y") + # Un graphique par pays
  labs(
    title = "Évolution annuelle du taux de croissance des énergies renouvelables (1990–2020)",
    x = "Année",
    y = "Taux de croissance (%)",
    caption = c("BUT Science des Données - Lisieux","Auteurs : Lom - Dabo - Oseni - Ndiaye")
  ) +
  theme_bw() +
  theme(legend.position = "none",   # Suppression de la légende (facettes suffisantes)
        plot.title = element_text(hjust = 0.5,
                                  face = "bold", 
                                  size = 14),
        plot.caption = element_text(hjust = c(0,1),
                                    face = "bold",
                                    colour = "purple"
        ))         


# =============================================================================
# QUESTION 9 (suite) : Quels sont les cinq pays présentant la plus forte
# croissance positive des énergies renouvelables
# entre 2018 et 2020 ?
# =============================================================================

# Étape 5 : Sélectionner uniquement les années 2018 à 2020
taux_3ans <- taux_croiss_EU27 |> 
  filter(Year %in% c(2018, 2019, 2020)) |>  # Période récente
  select(-total) |>                        # Suppression de la colonne inutile
  tidyr::pivot_wider(
    names_from = Year,
    values_from = taux_croissance,
    names_prefix = "taux_crois_"
  )                                        # Passage en format large

# Étape 6 : Calculer la variation du taux de croissance sur 3 ans
variation_taux <- taux_3ans |> 
  mutate(
    taux_croissance = taux_crois_2020 - taux_crois_2018
  )

# Étape 7 : Identifier les 5 pays avec la plus forte croissance positive
top5 <- variation_taux |> 
  filter(taux_croissance > 0) |>           # Conservation des croissances positives
  arrange(desc(taux_croissance)) |>        # Tri décroissant
  slice_head(n = 5) |>                     # Sélection du top 5
  mutate(
    highlight = ifelse(
      taux_croissance == max(taux_croissance),
      "max",
      "other"
    )
  )                                        # Mise en évidence du maximum

# Étape 8 : Représentation graphique du top 5
ggplot(
  top5,
  aes(
    x = reorder(Country, taux_croissance),
    y = taux_croissance,
    fill = highlight
  )
) +
  geom_col() +                             # Diagramme en barres
  scale_fill_manual(values = c(
    "max" = "navy",
    "other" = "cadetblue3"
  )) +
  geom_text(
    aes(label = paste0(round(taux_croissance, 1), "%")),
    hjust = -0.1,
    size = 5
  ) +                                      # Ajout des valeurs numériques
  coord_flip() +                           # Barres horizontales
  labs(
    title = "Top 5 des pays dont le taux de croissance des énergies renouvelables\nest le plus élevé positivement entre 2018 et 2020", 
    x = "Pays", 
    y = "Taux de croissance (%)", 
    fill = "Légende",
    caption = c("BUT Science des Données - Lisieux","Auteur : Lom-Dabo-Oseni-Ndiaye"
    )
  ) +
  theme_minimal() +
  theme_bw()+
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0.5,
                                  face = "bold", 
                                  size = 14),
        plot.caption = element_text(hjust = c(0,1),
                                    face = "bold",
                                    colour = "purple"))


# ================================================================================
# QUESTION 10 : Quelle est la variabilité de la capacité électrique
# installée selon les grandes catégories d’énergie
# dans les 10 principaux pays producteurs européens ?
# ===============================================================================

# Étape 1 : Regrouper les types d’énergie en grandes catégories
dataset_grouped <- dataset %>%
  mutate(
    Energy_Group = case_when(
      Type == "Combustible Fuels" ~ "Énergie fossile",
      Type == "Nuclear" ~ "Énergie nucléaire",
      TRUE ~ "Énergie renouvelable"
    )
  )

# Étape 2 : Identifier les 10 pays ayant la production moyenne la plus élevée
top10_countries <- dataset_grouped %>%
  group_by(Country) %>%
  summarise(mean_power = mean(Power, na.rm = TRUE)) %>%
  arrange(desc(mean_power)) %>%
  slice_head(n = 10) %>%
  pull(Country)

# Étape 3 : Calculer le coefficient de variation (CV)
dataset_cv <- dataset_grouped %>%
  filter(Country %in% top10_countries) %>%
  group_by(Country, Energy_Group) %>%
  summarise(
    mean_power = mean(Power, na.rm = TRUE),  # Moyenne
    sd_power = sd(Power, na.rm = TRUE),      # Écart-type
    CV = sd_power / mean_power,              # Coefficient de variation
    .groups = "drop"
  )

# Étape 4 : Visualiser la variabilité de la capacité installée
ggplot(dataset_cv, aes(x = Country, y = CV, fill = Energy_Group)) +
  geom_col(position = "dodge", color = "black", linewidth = 0.3) +
  scale_fill_manual(values = c(
    "Énergie fossile" = "yellow4",
    "Énergie nucléaire" = "red3",
    "Énergie renouvelable" = "green4"
  )) +
  labs(
    title = "Variabilité de la capacité électrique installée en Europe (1990–2020)",
    subtitle = "Coefficient de variation par grande catégorie d’énergie\n(10 principaux pays producteurs)",
    x = "Pays",
    y = "Coefficient de variation",
    fill = "Type d’énergie",
    caption = c("BUT Science des Données - Lisieux", "Auteurs : Lom-Dabo-Oseni-Ndiaye")
  ) +
  theme_bw()+
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top",
    plot.title = element_text(hjust = 0.5,
                              face = "bold", 
                              size = 14),
    plot.subtitle = element_text(hjust = 0.5,
                              size = 10),
    plot.caption = element_text(hjust = c(0,1),
                                face = "bold",
                                colour = "purple")
  )


# =======================================================
# FIN DU SCRIPT
# =======================================================








