#0. Initialisation----
library(terra)
library(ggplot2)
library(exactextractr)
library(dplyr)
library(rasterVis)
library(RColorBrewer)
library(sf)
library(lubridate)
library(tidyterra)
library(paletteer)
library(patchwork)

#set working directory to project folder
setwd("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

#setting output directory to save results
output_dir <- "output/03_climate_change_analysis/"

#1. Import data----
communes_path <- "data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.shp"
neg_communes <- st_read("output/03_climate_change_analysis/shapefiles/negative_R0_difference_communes.shp")$NAME
temp_current <- rast("data/processed/temperature/temperature_2004_2023.nc")
temp_future <- rast("data/processed/temperature/CH2018_2030_2040_avgr_RCP85.nc")
mosquito_current <- rast("data/processed/mosquito/mosquito_adults_2004_2023.nc")
mosquito_future <- rast("data/processed/mosquito/mosquito_adults_2030_2039_RCP85.nc")
elev <- rast("data/processed/elevation/elevation_2km.tif")

#2. Date restriction to 2014-2023----
#the *current" data runs from 2004 to 2023, but we are only interested in 2014-2023

date_restrict <- function(raster, start_date, end_date){
  
  start_date <- as.Date("2014-01-01")
  end_date <- as.Date("2023-12-31")
  times <- as.Date(time(raster))
  raster_restricted <- raster[[times >= start_date & times <= end_date]]
}

temp_current <- date_restrict(temp_current) #restrict to 2014-2023
mosquito_current <- date_restrict(mosquito_current) #restrict to 2014-2023

# 3. Calculate average daily values----
# Calculate average values for temperature and mosquitoes per day, month and year

avg_daily <- function(raster) {
  # Extract day of year (1 to 366)
  times <- as.Date (time(raster))
  day_of_year <- as.numeric(format(times, "%j"))
  
  # Calculate mean temperature for each day of year (grouping layers by day_of_year)
  avg_daily <- tapp(raster, day_of_year, mean, na.rm=TRUE)
  names(avg_daily) <- paste0("day_", 1:nlyr(avg_daily))
  
  #remove 29th of feb (day 60), to easily compare to other rasters
  avg_daily <- avg_daily[[-60]]
  
  #assign dates as time, using any non-leap year as a template
  dates <- ymd("2001-01-01") + days(0:364)
  time(avg_daily) <- dates
  
  # Return the results as a list
  daily_avg = avg_daily
  
}

current_avg_daily_temp <- avg_daily(temp_current)
current_avg_daily_mosq <- avg_daily(mosquito_current)                          
future_avg_daily_mosq <- avg_daily(mosquito_future)

#temp_future already exist as daily average temp values. We only need to 
#assign dates, as there is no 'time' attributes at the moment
dates <- ymd("2001-01-01") + days(0:364)
time(temp_future) <- dates
future_avg_daily_temp <- temp_future

#remove unused rasters and clean up your memory

rm(temp_current, temp_future, mosquito_current, mosquito_future)
gc()  

#4. Calculate 
  
