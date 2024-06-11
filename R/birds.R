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

library(terra)
library(raster)
library(rasterVis)

#Import----

#import datasets (the print each time is optional)
Bird_grid=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/birds/amsel.tif")
#Bird_grid

Climate_grid=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/climate/TminM_ch01r.swiss.lv95_197101010000_197112010000.nc")
Climate_grid

#CRS conversion----
#convert datasets to same crs; need to first define crs for bird data (because
#isn't defined in original dataset)
crs(Bird_grid) = "EPSG:21781"
Bird_grid = project(Bird_grid, "EPSG:4326")
Climate_grid = project(Climate_grid, "EPSG:4326")

levelplot(Bird_grid)

#Harmonise (resample)----

#resample uses a bilinear approach - a method to harmonise the pixels
#using terra package to resample
#example: resampled_raster <- resample(input_raster, y=template_raster, method="bilinear")

resampled_bird = resample(Bird_grid, y=Climate_grid, method="bilinear")

#Graph----
#make a a graph using ggplot2 and sf, to superimpose bird and climate data
library(ggplot2)
library(sf)

#convert SpatRaster data to dataframes, so that ggplot2 can use them
df_Bird_grid = as.data.frame(resampled_bird, xy=TRUE, na.rm=TRUE)
df_Climate_grid = as.data.frame(Climate_grid, xy=TRUE, na.rm=TRUE)

#create base map using climate data
ggplot() +
  geom_raster(data = df_Climate_grid, aes(x=x, y=y, fill=TminM_12)) +
  scale_fill_viridis_c() +
  theme_minimal()

#add second dataset as layer on top

ggplot() +
  geom_raster(data = df_Climate_grid, aes(x=x, y=y, fill=TminM_12)) +
  scale_fill_viridis_c(guide = "legend") +
  geom_raster(data = df_Bird_grid, aes(x=x, y=y, alpha=amsel, fill=amsel)) +
  scale_alpha_continuous(range=c(0.2, 0.8)) +
  scale_fill_gradientn(colors = rev(terrain.colors(10)), na.value = "transparent", guide = "legend") +
  theme_minimal()

ggplot() +
  geom_raster(data = df_Climate_grid, aes(x=x, y=y, fill=TminM_12)) +
  scale_fill_viridis_c() +
  geom_raster(data = df_Bird_grid, aes(x=x, y=y, alpha=amsel, fill=amsel)) +
  scale_alpha_continuous(range=c(0.2, 0.8)) +
  scale_fill_gradientn(colors = rev(terrain.colors(10))) +
  theme_minimal()
