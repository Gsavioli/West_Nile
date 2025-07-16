setwd("~/Uni/Master/Fourth Semester/Master Thesis/Code/Data")
library(terra)

# Load the 200m elevation raster (.asc format)
elev_200m <- rast("raw/elevation/DHM200.asc")
crs(elev_200m) <- "EPSG:21781" #setting CRS from Swisstopo info : Système de coordonnées : MN03 NF02

# Load the temperature raster (2km resolution)
temp_2km <- rast("raw/climate/current_model/CH2018_2030_2040_avgr_RCP26.nc")

#project the elev raster
elev_200m_proj <- project(elev_200m, temp_2km)

# Step 1: Crop the elevation raster to the extent of the temperature raster
elev_cropped <- crop(elev_200m_proj, temp_2km)

# Step 2: Mask the elevation raster so that it only covers valid temperature data
elev_masked <- mask(elev_cropped, temp_2km[[1]])

# Step 3: Resample the elevation raster to match the 2km resolution grid of the temperature raster
# Use bilinear interpolation or mean depending on your needs
elev_resampled <- resample(elev_masked, temp_2km, method = "average")


