#### Master's thesis R code
#### Reda Zahri 21.03.25
#### Preprocessing of the bird abundance files (from nesting pairs to adult bird density)

# Load required library
library(terra)

#setting working directory
setwd("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/")

# Load bird data (in nesting pairs, 1x1 km resolution)
amsel <- rast("data/raw/birds/amsel.tif")
elster <- rast("data/raw/birds/elster.tif")
haussperling <- rast("data/raw/birds/haussperling.tif")
stockente <- rast("data/raw/birds/stockente.tif")
nebelkraehe <- rast("data/raw/birds/nebelkrähe.tif")
# Load also temperature data as a ref grid
ref_grid <- rast ("data/raw/climate/current_model/CH2018_2030_2040_avgr_RCP26.nc")


# Sum the different species to obtain total nesting pairs per pixel
Bird_grid <- amsel + elster + haussperling + stockente + nebelkraehe
names(Bird_grid) <- "NestingPairs"

# Define CRS (CH1903 / LV03: EPSG 21781), then reproject to WGS84 (EPSG:4326)
crs(Bird_grid) <- "EPSG:21781"
Bird_grid <- project(Bird_grid, "EPSG:4326")

# Multiply by 2 to approximate the number of adult birds (2 parents per nesting pair)
Bird_grid <- Bird_grid * 2
names(Bird_grid) <- "AdultBirds"

# Resample the raster to match the resolution and extent of the reference grid (2x2 km),
# summing values to reflect total adult bird density per 2x2 km cell
harmonised_bird <- resample(Bird_grid, y = ref_grid, method = "sum")

# Save the harmonised bird raster
writeRaster(harmonised_bird, "data/processed/birds/harmonised_bird.tif", overwrite = TRUE)
