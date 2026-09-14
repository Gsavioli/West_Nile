#BACKGROUND---------------------------------------------------------------------
# Script:     Elevation Extract
# Authors:    Reda Zahri
# Date:       March 2025
# Description:
#   - Preprocessing the 200m resolution patches got from Swisstopo ASCII DHM into a 2km resolution TIFF raster
#<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<

# 0. Initialisation----
rm(list=ls())

#importing modules
library(terra)

#setting working directory
setwd("C:/Users/gs20v219/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

# 1. Load data----
#Load the 200m elevation raster (.asc format)
elev_200m <- rast("data/raw/elevation/DHM200.asc")
crs(elev_200m) <- "EPSG:21781" #setting CRS from Swisstopo info : <<Système de coordonnées : MN03 NF02>>

#Load the temperature raster (2km resolution)
temp_2km <- rast("data/raw/temperature/CH2018_2030_2040_avgr_RCP26.nc")

# 2. Processing and save----
#project the elev raster
elev_200m_proj <- project(elev_200m, temp_2km)

#Crop the elevation raster to the extent of the temperature raster
elev_cropped <- crop(elev_200m_proj, temp_2km)

#Mask the elevation raster so that it only covers valid temperature data
elev_masked <- mask(elev_cropped, temp_2km[[1]])

#Resample the elevation raster to match the 2km resolution grid of the temperature raster
#Use bilinear interpolation or mean (average) depending on your needs
elev_resampled <- resample(elev_masked, temp_2km, method = "average")

#saving the raster to the processed data folder
writeRaster(elev_resampled, filename = "data/processed/elevation/elevation_2km.tif", overwrite = TRUE)



