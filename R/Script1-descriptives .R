#Information----

#Title: "Script1-Descriptives"
#Author: Giulia Savioli & Lilian Goepp 
#Date: June 2024
##Goals----
# 1: to create plots of the geographical densities of the Birds, Mosquitoes and
#Horses in Switzerland and plot geographical climate data for Switzerland
# 2: To harmonise the different density data with the climate data.

##Data Sources----
# Bird data: Vogelwarte, Jérôme Guélat
# Mosquito data: Model data from Lilian Goepp
#Horse data: TVD
#Climate data: Météosuisse


#Install packages----

#install.packages("terra")
#install.packages("ggplot2")
#install.packages("sf")
#install.packages("dplyr")
#install.packages("tmap")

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

#Descriptives maps----

library(ggplot2)
library(sf)

#in all cases, convert datasets to the same crs first (EPSG:4326)

##climate----
#convert SpatRaster data to dataframes, so that ggplot2 can use them
Climate_grid = project(Climate_grid, "EPSG:4326")
df_Climate_grid = as.data.frame(Climate_grid, xy=TRUE, na.rm=TRUE)

climate_plot = ggplot() +
  geom_raster(data = df_Climate_grid, aes(x=x, y=y, fill=TminM_12)) +
  scale_fill_viridis_c() +
  theme_minimal()

ggsave("climate_plot.png", plot = climate_plot,
       path = "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/output/figures",
       width = 6, height = 4, units = "in", dpi = 300)

##birds----
#define crs for bird data first (isn't defined in original dataset), 
#then convert crs to EPSG:4326
crs(Bird_grid) = "EPSG:21781"
Bird_grid = project(Bird_grid, "EPSG:4326")
df_Bird_grid = as.data.frame(Bird_grid, xy=TRUE, na.rm=TRUE)
df_Bird_grid$amsel2 = df_Bird_grid$amsel*2 
#(bird data *2 because original data is a count of nesting pairs)

bird_plot = ggplot() +
  geom_raster(data = df_Bird_grid, aes(x=x, y=y, fill=amsel2)) +
  scale_fill_viridis_c() +
  theme_minimal()

ggsave("bird_plot.png", plot = bird_plot,
       path = "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/output/figures",
       width = 6, height = 4, units = "in", dpi = 300)

##horses----
###data cleaning----

#1.remove all but coordinate columns 
df_Horse_grid = Horse_grid[, c("Coordinate.Y.AH.CUR","Coordinate.X.AH.CUR")]

#2. check for outliers (probably incorrect data)
plot(df_Horse_grid$Coordinate.X.AH.CUR)
plot(df_Horse_grid$Coordinate.Y.AH.CUR)
which(df_Horse_grid$Coordinate.X.AH.CUR<1000000)

#3.remove outliers, and optionally select only a sample of the data (e.g. 1:1000)
Horse_grid_plot=df_Horse_grid[Horse_grid$Coordinate.X.AH.CUR>=1000000,]
Horse_grid_plot=Horse_grid_plot[1:nrow(Horse_grid_plot),]

###plot----
#Plotting the coordinates of individual horses in Switzerland. First convert
#to an sf object and specify the crs. Then, use tm_shape from tmap to plot it. 
library(tmap)
geom_horse=st_as_sf(Horse_grid_plot,coords = c("Coordinate.Y.AH.CUR","Coordinate.X.AH.CUR"),crs=2056)
geom_horse = st_transform(geom_horse, "EPSG:4326")
horse_point = tm_shape(geom_horse)+tm_dots()

tmap_save(horse_point, "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/output/figures/horse_point.png", width = 8, height = 6, units = "in", dpi = 300)

#Harmonise----

##Rasterize horse data----
#First rasterize horse data (it is still a dataframe)
harmonised_horse <- terra::rasterize(geom_horse, Climate_grid, fun = "count")

##Resample bird data----
#this is not necessary for the horse data, because we already pixellated it
#according to the same pixels as in climate data.
#Resample uses a sum approach - a method to harmonise the pixels. Sum will add
#together the values for all the parts of pixels contained within the
#destination pixel
#Use terra package to resample, example: 
#resampled_raster <- resample(input_raster, y=template_raster, method="sum")

harmonised_bird = resample(Bird_grid, y=Climate_grid, method="sum")

#the two lines below check that you haven't lost any data from the resample
global(harmonised_bird, sum, na.rm=TRUE)
global(Bird_grid, sum, na.rm=TRUE)

##export hamonised datasets

writeRaster(Climate_grid, "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/climate_R0.tif", overwrite=TRUE)
writeRaster(harmonised_bird, "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/bird_R0.tif", overwrite=TRUE)
writeRaster(harmonised_horse, "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/horse_R0.tif", overwrite=TRUE)
