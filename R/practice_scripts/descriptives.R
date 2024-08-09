#Information----

#Title: "birds"
#Author: Giulia Savioli & Lilian Goepp 
#Date: March 2024
#Goal: to investigate bird density data, delivered by Vogelwarte and harmonise
#it with climate data.

#Install packages----

#install.packages("terra")
#install.packages("lattice")
#install.packages("ggplot2")
#install.packages("sf")
#install.packages("dplyr")

library(terra)
library(raster)
library(rasterVis)
library(dplyr)

#Import----

#import datasets (the print each time is optional)
Climate_grid=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/climate/TminM_ch01r.swiss.lv95_197101010000_197112010000.nc")
#Climate_grid

Bird_grid=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/birds/amsel.tif")
#Bird_grid

Horse_grid=read.csv2("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/Horses_CH.csv")
#Horse_grid

#CRS conversion----
#convert datasets to same crs; need to first define crs for bird data (because
#isn't defined in original dataset)
crs(Bird_grid) = "EPSG:21781"
Bird_grid = project(Bird_grid, "EPSG:4326")
Climate_grid = project(Climate_grid, "EPSG:4326")

#use levelplot to visualise the data (have I plotted the correct thing?)
levelplot(Bird_grid)

#Graph----
#make a a graph using ggplot2 and sf, to superimpose bird and climate data
library(ggplot2)
library(sf)

#convert SpatRaster data to dataframes, so that ggplot2 can use them
df_Bird_grid = as.data.frame(Bird_grid, xy=TRUE, na.rm=TRUE)
df_Bird_grid$amsel2 = df_Bird_grid$amsel*2
df_Climate_grid = as.data.frame(Climate_grid, xy=TRUE, na.rm=TRUE)

#create presentation map using climate data
ggplot() +
  geom_raster(data = df_Climate_grid, aes(x=x, y=y, fill=TminM_12)) +
  scale_fill_viridis_c() +
  theme_minimal()

#create presentation map using bird data
ggplot() +
  geom_raster(data = df_Bird_grid, aes(x=x, y=y, fill=amsel2)) +
  scale_fill_viridis_c() +
  theme_minimal()

#creat presentation map using hrose data

#Harmonise (resample)----

#resample uses a sum approach - a method to harmonise the pixels. Sum will add
#together the values for all the parts of pixels contained within the
#destination pixel
#Use terra package to resample, example: 
#resampled_raster <- resample(input_raster, y=template_raster, method="sum")

resampled_bird = resample(Bird_grid, y=Climate_grid, method="sum")



global(resampled_bird, sum, na.rm=TRUE)
global(Bird_grid, sum, na.rm=TRUE)
