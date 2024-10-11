#Lilian's ideas----

library(terra)

C=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/climate/West Nile Climate Scenario data/CH2018_tas_SMHI-RCA_NORESM_EUR44_RCP45_QMgrid_1981-2099restrict_2020_2030.nc")

t=global(C,function(x)all(is.na(x)))

plot(t$global)

t$global

plot(C[[1]])

NAs_raster = rast(C)

#Information----

#Title: "Script2-R0 Risk map"
#Author: Giulia Savioli & Lilian Goepp 
#Date: August 2024

##Goals----
# To create a a single raster file which summarises the average temperature
#value for each day of the year 2030, from the different RCP45 models (there
#are 25 different RCP models).

##Data Sources----
#Climate scenario data from Météosuisse.

rm(list = ls())
gc()

#Install packages----
#install.packages("terra")
#install.packages("raster")

#START HERE----

library(terra)

#1. Climate file - set directory and create list----
file_paths <- list.files("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/climate/2030", pattern = "\\.nc$", full.names = TRUE)
num_simulations <- length(file_paths)

#2. Initialise storage rasters----
#Initialise sum and NA count rasters - initialise them as NULL, so that you can
#then initialise them in the loop (for the first iteration, they are NULL, then
#using if else, you can accumulate from the second iteration onwards)
sum_raster2030 <- NULL
na_count_raster <- NULL

#3. Loop
#With the loop we want to perform the same equation on the 25 files (RCP45 
#climate scenarios simulations from météosuisse): 1. remove all years except
#2030, 2. calculate the average temperature value for each day of 2030 across
#all the files (taking into account that each files contains some NA values)


for (file in file_paths) {
  # Load the raster
  r <- rast(file)
  
  #remove all years except 2030
  total_layers <- nlyr(r)
  r <- subset(r, (total_layers - 364):total_layers)
  
  # Create a NA mask - convert
  is_na_raster <- is.na(r)
  
  # Replace NAs with 0
  r[is_na_raster] <- 0
  
  # Initialize sum and na_count rasters on the first iteration
  if (is.null(sum_raster2030)) {
    sum_raster2030 <- r
    na_count_raster <- is_na_raster
  } else {
    # Accumulate the sum
    sum_raster2030 <- sum_raster2030 + r
    
    # Accumulate the NA count
    na_count_raster <- na_count_raster + is_na_raster
  }
}

# Calculate the average, avoiding division by zero
average_raster2030 <- sum_raster2030 / (num_simulations - na_count_raster)

# Save the average raster
writeRaster(average_raster2030, "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/2030_avg_scenario/2030_avg_scenario.tif", overwrite = TRUE)

plot(average_raster2030["tas_4000"])


