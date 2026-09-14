#BACKGROUND---------------------------------------------------------------------
# Script:     Temperature Extract
# Authors:    Reda Zahri
# Date:       March 2025
# Description:
#   - Preprocessing of the 4 average daily temperature files for 2004-2023
#<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<

rm(list=ls())

#importing modules
library(terra)

#setting working directory
setwd("C:/Users/gs20v219/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

#importing .nc temp files 
files <- c("data/raw/temperature/obs_temp_04_08.nc", 
           "data/raw/temperature/obs_temp_09_13.nc", 
           "data/raw/temperature/obs_temp_14_18.nc", 
           "data/raw/temperature/obs_temp_19_23.nc")

#importing every raster each at the same time
rasters <- lapply(files, rast)
temp_raster<-do.call(c, rasters)
dates<-seq(as.Date("2004-01-01"), as.Date("2023-12-31"), by = "day")

#add manually the dates to temp_raster
time(temp_raster) <- dates
nlyr(temp_raster) == length(dates) #check if the dates is corresponding to the number of layers (number of daily temp observation)

#saving file
writeCDF(temp_raster, filename = "data/processed/temperature/temperature_2004_2023.nc", varname = "daily_temp", overwrite = TRUE)
