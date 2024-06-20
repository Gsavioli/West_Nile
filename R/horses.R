#Information----

#Title: "birds"
#Author: Giulia Savioli & Lilian Goepp 
#Date: March 2024
#Goal: to investigate bird density data, delivered by Vogelwarte and harmonise
#it with climate data.

#Install packages----

#install.packages("terra")
#install.packages("sp")

#load packages
library(terra)
library(raster)
library(sp)

#Import----

#import csv dataset (the print is optional)
df_Horse_grid=read.csv2("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/Horses_CH.csv")
head(Horse_grid)

#Data cleaning----

#1.remove all but coordinate columns 
df_Horse_grid = Horse_grid[, c("Coordinate.Y.AH.CUR","Coordinate.X.AH.CUR")]

#2. check for outliers (probably incorrect data)
plot(df_Horse_grid$Coordinate.X.AH.CUR)
plot(df_Horse_grid$Coordinate.Y.AH.CUR)
which(df_Horse_grid$Coordinate.X.AH.CUR<1000000)

#3.remove outliers, and optionally select only a sample of the data (e.g. 1:1000)
Horse_grid_plot=df_Horse_grid[Horse_grid$Coordinate.X.AH.CUR>=1000000,]
Horse_grid_plot=Horse_grid_plot[1:nrow(Horse_grid_plot),]

#PART 1- Descriptive plot----
#Plotting the coordinates of individual horses in Switzerland. First convert
#to an sf object and specify the crs. Then, use tm_shape from tmap to plot it. 
library(sf)
geom_horse=st_as_sf(Horse_grid_plot,coords = c("Coordinate.Y.AH.CUR","Coordinate.X.AH.CUR"),crs=2056)
horse_point = tm_shape(geom_horse)+tm_dots()
horse_point

#PART 2- Pixellation----
#convert crs to the same one as the climate data
geom_horse = st_transform(geom_horse, "EPSG:4326")
Horse_grid <- terra::rasterize(geom_horse, Climate_grid, fun = "count")
levelplot(log(rasterized_points))
hist(rasterized_points)

#Export----
writeRaster(Horse_grid, "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/Horse_grid.tif", overwrite=TRUE)


#Notes----
#SpatialPointsDataFrame---- use shift*ctrl+C to remove #

# #create a SpatialPointsDataFrame specifyig which columns contain the coordinate
# #data and the crs
# 
# 
# 
# 
# 
# 
# Horse_grid = Horse_grid[, c("Coordinate.Y.AH.CUR","Coordinate.X.AH.CUR")]
# coords_spdf <- SpatialPointsDataFrame(Horse_grid[,c("Coordinate.X.AH.CUR", "Coordinate.Y.AH.CUR")],
#                                       data = Horse_grid,
#                                       proj4string = CRS("+init=epsg:2056"))
# 
# #coords_spdf <- SpatialPointsDataFrame(Horse_grid[,c("Coordinate.X.AH.CUR", "Coordinate.Y.AH.CUR")],
#                                       # data = Horse_grid,
#                                       # crs=2056)
# Horse_grid_plot=Horse_grid[1:115664,]
# Horse_grid_plot=Horse_grid_plot[Horse_grid_plot$Coordinate.X.AH.CUR>=1000000,]
# library(sf)
# geom_horse=st_as_sf(Horse_grid_plot,coords = c("Coordinate.Y.AH.CUR","Coordinate.X.AH.CUR"),crs=2056)
# 
# 
# plot(Horse_grid$Coordinate.X.AH.CUR)
# plot(Horse_grid$Coordinate.Y.AH.CUR)
# which(Horse_grid$Coordinate.X.AH.CUR<1000000)
# 
# install.packages("osmdata")
# 
# library(tmap)
# library(rworldmap)
# library(rnaturalearth)
# library(osmdata)
# 
# tmap_mode("view")
# tmap_mode("plot")
# 
# horse_point = tm_shape(geom_horse)+tm_dots()
# horse_point
# 
# ch_outline = tm_shape(ch)+
#   tm_borders(lwd = 2, col = "black")
# 
# tmap_arrange(horse_point, ch_outline, nrow = 1)
# 
# data(World)
# ch = World[World$name == "Switzerland", ]
# 
# tm_shape(ch) +
#   tm_polygons()
# 
# #Pixellate horse data----
# 
# #first, define the data that you want (so, only coordinates) and
# #get the extent of the points
# 
# ext = extent(coords_spdf)
# 
# # Define desired resolution
# resolution <- 2000  # Resolution in meters
# 
# r = raster(ext, res=res)
# 
# # Rasterize the SpatialPointsDataFrame
# 
# 
# Horse_raster <- rasterize(coords_spdf, raster(extent(coords_spdf), res=resolution), fun='count')
# 
# levelplot(Horse_raster)
# 
# ggplot() +
#   geom_raster(data = df_Climate_grid, aes(x=x, y=y, fill=TminM_12)) +
#   scale_fill_viridis_c() +
#   theme_minimal(
# 
# 
# 
# Climate_grid=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/climate/TminM_ch01r.swiss.lv95_197101010000_197112010000.nc")
# Climate_grid
# 
# 
# 
# 
# save(geom_horse, file="C:/Users/Giulia/Desktop/delete_me")
# 
# save()
