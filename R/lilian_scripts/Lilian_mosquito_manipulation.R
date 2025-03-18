

library(terra) 

# Change le répertoire de travail pour s'assurer que le script utilise bien l'emplacement du fichier en cours d'édition.
setwd(dirname(rstudioapi::getSourceEditorContext()$path))

path_to_culex = "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/mosquito/culex_pipiens_2010_2023.nc"
Culex = rast(path_to_culex)

# Identifie les layers du raster contenant les données sur les adultes, en excluant les layers associées à la diapause (repos hivernal).
subset_adult = which(grepl("adult", names(Culex)) & !grepl("diap", names(Culex)))
Culex_adult = Culex[[subset_adult]] # Crée un nouvel objet raster "Culex_adult" avec uniquement les layers pertinentes pour les adultes

Culex_adult

# Définit une plage de dates entre le 1er janvier 2018 et le 31 décembre 2023
time_range = seq(as.Date("2018-1-1"), as.Date("2023-12-31"), by = 1)

# Plage de date du raster :
time(Culex_adult)

# Sélectionne les layers du raster qui correspondent à cette plage de dates
subset_time = which(time(Culex_adult) %in% time_range)
Culex_adult_1823 = Culex_adult[[subset_time]] # Crée un raster limité aux années 2018-2023

# Charge le package lubridate pour faciliter la manipulation des dates
library(lubridate)
year_rast = year(time(Culex_adult_1823)) # Extrait l'année de chaque layer du raster

# Calcule la moyenne annuelle des valeurs du raster et la visualise en prenant le logarithme
plot(log(tapp(Culex_adult_1823, year_rast, mean, na.rm = TRUE)))

# Extrait le mois de chaque couche temporelle du raster pour faire des analyses mensuelles
month_rast = month(time(Culex_adult_1823))
# Calcule la moyenne mensuelle des valeurs du raster et affiche le résultat en prenant le logarithme
plot(log(tapp(Culex_adult_1823, month_rast, mean, na.rm = TRUE)), range = c(0, 20))

# Sélectionne les mois d'avril à août pour correspondre à la période de nichage des oiseaux
subset_breeding = which(month_rast > 3 & month_rast < 9)
Culex_adult_1823_birdseason = Culex_adult_1823[[subset_breeding]] # Crée un raster avec uniquement les mois de la saison de reproduction des oiseaux

# Affiche les dates associées aux layers sélectionnées pour la période de nichage
time(Culex_adult_1823_birdseason)