#### Master's thesis R code
#### Reda Zahri 21.03.25
#### Preprocessing of the 4 daily temperatures files in Switzerland
rm(list=ls())

#importing modules
library(terra)

#setting working directory
setwd("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/")

#importing .nc temp files
files <- c("data/raw/climate/current_model/obs_temp_04_08.nc", 
           "data/raw/climate/current_model/obs_temp_09_13.nc", 
           "data/raw/climate/current_model/obs_temp_14_18.nc", 
           "data/raw/climate/current_model/obs_temp_19_23.nc")

#importing every raster each at the same time
rasters <- lapply(files, rast)
temp_raster<-do.call(c, rasters)
dates<-seq(as.Date("2004-01-01"), as.Date("2023-12-31"), by = "day")

#add mannually the dates to temp_raster
time(temp_raster) <- dates
nlyr(temp_raster) == length(dates) #check if the dates is corresponding to the number of layers (number of daily temp observation)

#saving file
writeCDF(temp_raster, filename = "data/processed/temperature/temperature_2004_2023.nc", varname = "daily_temp", overwrite = TRUE)
#saving also as a R object
#saveRDS(temp_raster_2004_2023, file = "raw/Input_Data/temperature_2004_2023.rds")
