#Information----

#Title: "Mosquito_investigate"
#Author: Giulia Savioli 
#Date: November 2024

##Goals----
# To create a single raster file with the abundance of adult mosquitoes per day,
#for an average year, using data from start of 2010 to end of 2023.

##Data Sources----
#Culex pipeiens mosquito abundance dataset derived from model by Lilian Goepp.

rm(list = ls())
gc()

library(terra)
library(raster)
library(lubridate)

M <- rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/mosquito/culex_pipiens_2010_2023.nc")

#1. Inspect file----
#view structure of file
M

#plot a day of data to see what it looks like
plot(M[[160]])

#see the names of the variables
names(M)

#see the different sources in the file (there are 4 in this dataset)
sources(M)

M[[2]]
#this seems to only yield info about the first layer from the first source

#2. Comparison plot life stages----

#plotting the different sources side-by-side to compare
day_num <- 365+62  # Change this to the desired day

# Extract the layer for the specified day from each source
adult_diap <- M[[day_num]]
adult <- M[[day_num + nlyr(M)/4]]
egg <- M[[day_num + 2*nlyr(M)/4]]
larvae <- M[[day_num + 3*nlyr(M)/4]]

par(mfrow=c(2,2))

plot(adult_diap, main="adult diapause")
plot(adult, main="adult")
plot(egg, main="egg")
plot(larvae, main="larvae")

par(mfrow=c(1,1))  # Reset plot layout

#3. Adult only----
#now, i want to create a single file, with only adult data

#determine number of layers in each source
num_layers_per_source <- nlyr(M) / 4

#make the indexes for source 2 (adult), then create a raster with only adult data
start_index <- num_layers_per_source + 1
end_index <- 2 * num_layers_per_source

M_adult_raster <- M[[start_index:end_index]]

#limit to only the years I am interested in
M_adult_14_18 <- M_adult_raster[[time(M_adult_raster) >= as.Date("2014-01-01") & time(M_adult_raster) <= as.Date("2018-12-31")]]
M_adult_19_23 <- M_adult_raster[[time(M_adult_raster) >= as.Date("2019-01-01") & time(M_adult_raster) <= as.Date("2023-12-31")]]

writeRaster(M_adult_14_18, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/M_adult_14_18.tif", overwrite=TRUE)
writeRaster(M_adult_19_23, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/M_adult_19_23.tif", overwrite=TRUE)


crs(M_adult_18_23)

# #4. Average year ----
# #create a single file with data from an 'average year' - i.e. a file with 365
# #layers, each layer is a day and has the average mosquito abundance for that day,
# #for the years 2010-2023.
# 
# dates <- time(M_adult_raster)
# 
# #remove 29th feb in all leap years, so all years have 365 days
# 
# #first identify the leap years
# leap_years <- unique(year(dates[month(dates) == 2 & day(dates) == 29]))
# 
# #function to remove leap days
# remove_leap_day <- function(date) {
#   if (year(date) %in% leap_years && month(date) == 2 && day(date) == 29) {
#     return(NA)
#   }
#   return(date)
# }
# 
# #create a new set of dates, missing the leap days
# new_dates <- as.Date(sapply(dates, remove_leap_day))
# 
# #finally, remove the leap days from your original raster:
# M_adult_non_leap <- M_adult_raster[[which(!is.na(new_dates))]]
# time(M_adult_non_leap) <- new_dates[!is.na(new_dates)]
# #verify:
# nlyr(M_adult_non_leap)
# nlyr(M_adult_raster)
# 
# #now we make the average year mosquito raster. first, create a function that
# #extracts the day of the year (1-365) of each date in your raster
# dates <- time(M_adult_non_leap)
# 
# day_of_year <- function(date) {
#   as.integer(format(date, "%j"))
# }
# 
# doy <- day_of_year(dates)
# 
# M_average <- tapp(M_adult_non_leap, index = doy, fun = mean)
# 
# time(M_average)
# plot(M_average[[160]])
# plot(M_adult_raster[[300]])
# 
# nlyr(M_average)
# 
# M_average <- M_average[[1:365]]

#terra::writeRaster(M_average, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/mosquito_adult.tif", overwrite=TRUE)

