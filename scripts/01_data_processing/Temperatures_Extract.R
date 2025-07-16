#### Master's thesis R code
#### Reda Zahri 21.03.25
rm(list=ls())
####Temp data managment

##Modules
library(terra)

#setting working directory
setwd("~/Uni/Master/Fourth Semester/Master Thesis/Code/Data/")


#importing .nc temp files 
files <- c("raw/climate/current_model/obs_temp_04_08.nc", 
           "raw/climate/current_model/obs_temp_09_13.nc", 
           "raw/climate/current_model/obs_temp_14_18.nc", 
           "raw/climate/current_model/obs_temp_19_23.nc")

#comparing with rcp values
obs <- rast("raw/climate/current_model/obs_temp_04_08.nc")
rcp26 <- rast("raw/climate/current_model/CH2018_2030_2040_avgr_RCP26.nc")
rcp45 <- rast("raw/climate/current_model/CH2018_2030_2040_avgr_RCP45.nc")
rcp85 <- rast("raw/climate/current_model/CH2018_2030_2040_avgr_RCP85.nc")
time(obs)==time(rcp)

#importing every raster each at the same time
rasters <- lapply(files, rast)
temp_raster<-do.call(c, rasters)
dates<-seq(as.Date("2004-01-01"), as.Date("2023-12-31"), by = "day")

#add mannually the dates to temp_raster
time(temp_raster) <- dates
nlyr(temp_raster) == length(dates)

#extract 2004-2023 period
start_index <- which(time(temp_raster) >= as.Date("2004-01-01"))[1]  #1st layer of 2003
end_index <- which(time(temp_raster) <= as.Date("2023-12-31")) #last layer 

temp_raster_2004_2023 <- temp_raster[[start_index:max(end_index)]]

#saving file
writeCDF(temp_raster_2004_2023, filename = "raw/climate/current_model/temperature_2004_2023.nc", varname = "daily_temp", overwrite = TRUE)
#saving also as a R object
saveRDS(temp_raster_2004_2023, file = "raw/Input_Data/temperature_2004_2023.rds")
