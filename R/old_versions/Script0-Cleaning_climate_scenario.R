#Information----

#Title: "Script0-Cleaning climate scenario"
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
file_paths <- list.files("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/climate/2030", pattern = "\\.nc$", full.names = TRUE)
num_simulations <- length(file_paths)

#2. Initialise storage rasters----
#Initialise sum and NA count rasters - initialise them as NULL, so that you can
#then initialise them in the loop (for the first iteration, they are NULL, then
#using if else, you can accumulate from the second iteration onwards)
sum_raster2030 <- NULL
na_count <- NULL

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
  #r <- subset(r, (total_layers - 364):total_layers)
  r <- subset(r, (total_layers - (as.Date("2030-12-31")-as.Date("2023-1-1"))):(total_layers - (as.Date("2030-12-31")-as.Date("2023-12-31"))))
  
  # Create a raster where all NA values are TRUE (all other pixels where values 
  # are present are therefore FALSE). Then, create a raster a NA mask - convert
    is_na_count = is.na(r)
    is_na_count = global(is_na_count,function(x)all(x))$global
  
  # Initialize sum and na_count rasters on the first iteration
  if (is.null(sum_raster2030)) {
    sum_raster2030 <- r
    na_count <- is_na_count
  } else {
    # Accumulate the sum
    sum_raster2030 <- sum_raster2030 + r
    
    # Accumulate the NA count
    na_count <- na_count + is_na_count
  }
  
  print(file)
}
 
# Calculate the average, avoiding division by zero (NA)
average_raster2030 <- sum_raster2030 / (num_simulations - na_count)


# Save the average raster
writeRaster(average_raster2030, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/2030_avg_scenario.tif", overwrite = TRUE)
writeRaster(average_raster2030, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/2023_avg_scenario.tif", overwrite = TRUE)

plot(average_raster2030["tas_1099"])


#NOTES----

> plot(average_raster2030["tas_1099"])
> nlyr(average_raster2030)
[1] 365
> average_raster2030 - Climate_grid_2023
class       : SpatRaster 
dimensions  : 101, 220, 365  (nrow, ncol, nlyr)
resolution  : 0.02083333, 0.02083333  (x, y)
extent      : 5.927083, 10.51042, 45.76042, 47.86458  (xmin, xmax, ymin, ymax)
coord. ref. : lon/lat WGS 84 (CRS84) (OGC:CRS84) 
source(s)   : memory
varname     : tas 
names       :  tas_1097,   tas_1098,  tas_1099,  tas_1100,  tas_1101,   tas_1102, ... 
min values  : -13.85767, -12.029457, -9.006867, -8.442018, -11.62655, -12.604013, ... 
max values  :   1.63710,   2.598255,  2.845375,  3.427967,   2.80495,   2.659521, ... 
> plot(average_raster2030["tas_1299"])
> plot(average_raster2030["tas_1320"])
> diff_2023=average_raster2030 - Climate_grid_2023
> diff_2023
class       : SpatRaster 
dimensions  : 101, 220, 365  (nrow, ncol, nlyr)
resolution  : 0.02083333, 0.02083333  (x, y)
extent      : 5.927083, 10.51042, 45.76042, 47.86458  (xmin, xmax, ymin, ymax)
coord. ref. : lon/lat WGS 84 (CRS84) (OGC:CRS84) 
source(s)   : memory
varname     : tas 
names       :  tas_1097,   tas_1098,  tas_1099,  tas_1100,  tas_1101,   tas_1102, ... 
min values  : -13.85767, -12.029457, -9.006867, -8.442018, -11.62655, -12.604013, ... 
max values  :   1.63710,   2.598255,  2.845375,  3.427967,   2.80495,   2.659521, ... 
> plot(diff_2023["tas_1097"])
> plot(diff_2023["tas_1197"])
> plot(diff_2023["tas_1297"])
> plot(diff["tas_1297"])
Error in h(simpleError(msg, call)) : 
  error in evaluating the argument 'x' in selecting a method for function 'plot': [subset] no (valid) layer selected
> plot(diff[[1]])
> plot(diff[[100]])
> diff_2023=average_raster2023 - Climate_grid_2023
Error: object 'average_raster2023' not found
