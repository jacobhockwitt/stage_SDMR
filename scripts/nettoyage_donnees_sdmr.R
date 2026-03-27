install.packages("devtools")
devtools::install_github("LimaRAF/plantR")

##Script nettoyage de données -- Sauvages de ma rue

##install libraries
install.packages("vctrs")
install.packages("dplyr")
library(dplyr)
library(stringr)
library(lubridate)
library(jsonlite)
library(tidyr)
library(sf)
library(plantR)

help(package = "plantR")

##Télécharger les données brutes 

data1 = read.csv("BASE SDMR 2011-2021 Good.csv", sep = ",")
data2 = read.csv("Data SDMR 2022 brutes.csv", sep = ";")
data3 = read.csv("cel_export 2023.csv", sep = ";")
data4 = read.csv("cel_export 2024.csv", sep = ",")
data5 = read.csv("cel_export 2025.csv", sep = ",")

data5$Date = gsub("225", "2025", data5$Date)

##Standardiser format des fichiers##

#transformer coordonnées géographiques pour qu'elles soient sous le format GeoJSON

data1 <- data1 %>%
  mutate(
    Coordonnées.géographiques = ifelse(
      is.na(ext.latitudeDebutRue) | is.na(ext.longitudeDebutRue) | is.na(ext.latitudeFinRue) | is.na(ext.longitudeFinRue),
      NA,
      paste0(
        '{"type":"LineString","coordinates":[[',
        ext.longitudeDebutRue, ',', ext.latitudeDebutRue, '],[',
        ext.longitudeFinRue, ',', ext.latitudeFinRue,
        ']]}'
      )
    )
  )

#corriger erreurs d'orthographe dans data1
readr::guess_encoding("BASE SDMR 2011-2021 Good.csv")

fix_fautes = function(x) {
  x = gsub("Ã®", "î", x)
  x = gsub("Ã©", "é", x)
  x = gsub("Ã¨", "è", x)
  x = gsub("Ã‰", "É", x)
  x = gsub("Ã»", "û", x)
  x = gsub("Ãª", "ê", x)
  x = gsub("Ã¢", "â", x)
  x = gsub("Ã´", "ô", x)
  x = gsub("Ã§", "ç", x)
  x = gsub("Å“", "œ", x)
  
  return(x)
}

data1$Commune = fix_fautes(data1$Commune)
data1$Auteur = fix_fautes(data1$Auteur)
data1$Station = fix_fautes(data1$Station)

##standardiser format de dates avant de tout mettre dans un seul data frame pour éviter ambiguïté des mm/dd/yyyy et dd/mm/yyyy

data1$Date = format(as.Date(data1$Date, format = "%m/%d/%Y"), "%Y-%m-%d")
data2$Date = format(as.Date(data2$Date, format = "%d/%m/%Y"), "%Y-%m-%d")
data3$Date = format(as.Date(data3$Date, format = "%d/%m/%Y"), "%Y-%m-%d")
data4$Date = format(as.Date(data4$Date, format = "%Y/%m/%d"), "%Y-%m-%d")
data5$Date = format(as.Date(data5$Date, format = "%Y/%m/%d"), "%Y-%m-%d")


#définir format cible des colonnes

col_cibles = c("espèce","famille","latitude","longitude","commune","référentiel taxonomique","référentiel géographique","milieu","date","station","coordonnées géographiques","auteur","côté rue")

##créer une clef des noms des colonnes -- à adapter selon les noms des colonnes dans vos fichiers

clef = c(
  "Nom.retenu" = "espèce",
  "Species" = "espèce",
  "Famille" = "famille",
  "Latitude" = "latitude",
  "Longitude" = "longitude",
  "Commune" = "commune",
  "Référentiel.taxonomique" = "référentiel taxonomique",
  "Référentiel.Géographique" = "référentiel géographique",
  "Milieu" = "milieu",
  "Date" = "date",
  "Station" = "station",
  "Coordonnées.géographiques" = "coordonnées géographiques",
  "Auteur" = "auteur",
  "ext.coteRue" = "côté rue")

##créer fonction pour tout standardiser

data_clean <- function(df) {
  
  # renommer colonnes
  names(df) <- clef[names(df)] %>% 
    ifelse(is.na(.), names(df), .)
  
  # ajouter colonnes si elles ne sont pas déjà présentes
  for (col in col_cibles) {
    if (!col %in% names(df)) {
      df[[col]] <- NA
    }
  }
  
  # ranger colonnes
  df <- df %>% select(all_of(col_cibles))
  
  
  return(df)
}

##Créer liste de dataframes qu'on veut nettoyer 

data_liste = list(data1, data2, data3, data4, data5)
liste_clean = lapply(data_liste, data_clean)
data_final <- dplyr::bind_rows(liste_clean)

##corriger format des dates
data_final$date = as.Date(data_final$date, format = "%Y-%m-%d")

##Enlever données qui n'ont pas de sens -- par exemple, pas d'espèce, pas de coordonnées, etc.

data_final = data_final[!(is.na(data_final$`coordonnées géographiques`) | data_final$commune =="" | data_final$`coordonnées géographiques` == "" | data_final$espèce == "" | is.na(data_final$latitude) | is.na(data_final$longitude)), ]


#Extraire coordonnées sous format GeoJSON
coords = lapply(data_final$`coordonnées géographiques`, function(x) {
  parsed = fromJSON(x)
  parsed$coordinates
})

#Identifier lignes où coordonnées sont fausses -- différence de longitude est 0.001 degrés et latitudes sont les mêmes
coords_fausses = sapply(coords, function(coord_set) {
  
  if (is.null(nrow(coord_set)) || nrow(coord_set) != 2) return(FALSE)
  
  same_lat  = coord_set[1, 2] == coord_set[2, 2]
  lon_diff  = abs(coord_set[1, 1] - coord_set[2, 1])
  close_lon = abs(lon_diff - 0.001) < 1e-9
  
  return(same_lat && close_lon)
})
#Enlever points avec erreurs de coordonnées car longueur de trottoir ne peut pas être obtenue
data_final = data_final[!coords_fausses, ]

##standardiser colonne espèce
data_final$espèce_clean = gsub("\\s+(subsp\\..*|var\\..*|f\\..*|\\(.*|[A-Z][a-z]*\\.?.*)$", "", data_final$espèce)

unique(data_final$espèce_clean)

##ajouter famille et genre pour les espèces pour lesquelles cette info manque
data_final = data_final %>%
  mutate(genre = gsub("\\s+.*", "", espèce_clean))
data_final$famille = getFamily(data_final$genre)

##standardiser colonne côté rue
data_final$côté_rue_clean <- data_final$`côté rue` %>%
  str_replace_all("2cotes", "les deux") %>%
  str_to_lower()

data_final$côté_rue_clean <- if_else(data_final$côté_rue_clean %in% c("pair", "impair", "les deux"), data_final$côté_rue_clean, NA_character_)

##standardiser colonne milieu
data_final$milieu_clean <- data_final$milieu %>%
  str_replace_all("PA", "pied d'arbre") %>%
  str_replace_all("&", ",") %>%
  str_replace_all("\\s*,\\s*", ",") %>%
  str_to_lower() %>%
  str_trim() %>%
  str_replace_all("fissures", "fissure") %>%
  str_replace_all("murs", "mur") %>%
  str_replace_all("haies", "haie") %>%
  str_replace_all("plates bandes", "plate bande") %>%
  na_if("")

data_final_expanded <- data_final %>%
  separate_rows(milieu_clean, sep = ",")

##attribuer ID unique à chaque observation
data_final_expanded <- data_final_expanded %>%
  group_by(commune, station, date) %>%
  mutate(
    base_ID = paste(commune, station, date, sep = "_"),
    coord_index = if(n_distinct(`coordonnées géographiques`) > 1) 
      LETTERS[as.integer(factor(`coordonnées géographiques`))] 
    else "",
    ID = if_else(coord_index == "", base_ID, paste0(base_ID, "_", coord_index))
  ) %>%
  select(-base_ID, -coord_index) %>%
  ungroup()

##Regrouper toutes les données pour un même trottoir
data_trot <- data_final_expanded %>%
  group_by(ID) %>%
  summarise(
    commune = first(commune),
    station = first(station),
    date = first(date),
    latitude = first(latitude),
    longitude = first(longitude),
    `coordonnées géographiques` = first(`coordonnées géographiques`),
    
    # Côté rue
    côté_rue_clean = case_when(
      n_distinct(côté_rue_clean, na.rm = TRUE) > 1 ~ "les deux",
      all(is.na(côté_rue_clean))                   ~ NA_character_,
      TRUE                                      ~ first(na.omit(côté_rue_clean))
    ),
    
    # Colonnes espèce
    nb_espèce = n_distinct(espèce_clean, na.rm = TRUE),
    espèces_présentes = paste(unique(na.omit(espèce_clean)), collapse = ", "),
    
    # colonnes milieu
    nb_milieu = if_else(n_distinct(milieu_clean, na.rm = TRUE) == 0, NA_integer_, n_distinct(milieu_clean, na.rm = TRUE)),
    milieu_list = if_else(
      all(is.na(milieu_clean)),
      NA_character_,
      paste(unique(na.omit(milieu_clean)), collapse = ", ")
    ),
    
    .groups = "drop"
  )

##calculer longueur de trottoir

data_trot <- data_trot %>%
  mutate(
    longueur_trot_m = sapply(`coordonnées géographiques`, function(geojson) {
      tryCatch({
        geom <- st_read(geojson, quiet = TRUE)
        coords <- st_coordinates(geom)
        pts <- st_as_sf(as.data.frame(coords), coords = c("X", "Y"), crs = 4326)
        pts <- st_transform(pts, crs = 2154)
        sum(as.numeric(st_distance(pts[-nrow(pts), ], pts[-1, ], by_element = TRUE)))
      }, error = function(e) NA)
    }),
    
    longueur_trot_m = case_when(
      côté_rue_clean == "les deux" ~ longueur_trot_m * 2,
      TRUE                     ~ longueur_trot_m
    )
  )

summary(data_trot$longueur_trot_m)

##Questions : est-ce qu'on enlève les lignes où longueur = 0 ? ou celles où la longueur est très très longue car sûrement c'est une erreur avec les coordonnées

data_trot_test = data_trot[(data_trot$longueur_trot_m < 1000) & data_trot$longueur_trot_m > 10, ]

##Contingency table pour analyser rapport entre espèces et milieux

# Step 1: Get unique species-milieu combinations per observation
espèce_milieu <- data_final_expanded %>%
  filter(!is.na(espèce_clean) & !is.na(milieu_clean)) %>%
  distinct(ID, espèce_clean, milieu_clean)  # Remove duplicate species-milieu pairs within the same observation

# Step 2: Count occurrences of each species-milieu combination across observations
espèce_milieu_count <- espèce_milieu %>%
  group_by(espèce_clean, milieu_clean) %>%
  summarise(count = n(), .groups = "drop")

# Step 3: Pivot to wide format
espèce_milieu_table <- espèce_milieu_count %>%
  pivot_wider(
    names_from = milieu_clean,
    values_from = count,
    values_fill = 0) %>% 
  mutate(Total = rowSums(across(where(is.numeric))))

