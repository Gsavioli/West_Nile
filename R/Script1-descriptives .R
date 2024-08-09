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

rm(list = ls())
gc()

#Install packages----

#install.packages("terra")
#install.packages("ggplot2")
#install.packages("sf")
#install.packages("tmap")

library(terra)
library(raster)
library(rasterVis)

#DEFINE YEAR OF ANALISIS----
year = 2023

#1.Import data----

#import datasets (the print each time is optional)


Climate_grid_max=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/climate/2023/TmaxD_ch01r.swiss.lv95_202301010000_202312310000.nc")
Climate_grid_min=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/climate/2023/TminD_ch01r.swiss.lv95_202301010000_202312310000.nc")
Climate_grid <- rast(Climate_grid_max)

# Calculate the average for corresponding layer
Climate_grid <- (Climate_grid_max + Climate_grid_min) / 2

#Climate_grid

amsel=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/birds/amsel.tif")
elster=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/birds/elster.tif")
haussperling=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/birds/haussperling.tif")
tuerkentaube=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/birds/türkentaube.tif")
nebelkraehe=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/birds/nebelkrähe.tif")

Bird_grid = amsel+elster+haussperling+tuerkentaube+nebelkraehe
varnames(Bird_grid) = "Birds"
names(Bird_grid) ="Birds"

rm(amsel, elster, haussperling, tuerkentaube, nebelkraehe)

#Bird_grid

Horse_grid=read.csv2("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/Horses_CH.csv")
#Horse_grid

#2.Descriptives maps----

library(ggplot2)
library(sf)

#in all cases, convert datasets to the same crs first (EPSG:4326)

##swiss borders----

# Read the shapefile and make it valid
#(becasue there were issues with the geometry before)
switzerland <- st_read("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp")
switzerland <- st_make_valid(switzerland)

# Manually create the EPSG:2056 CRS
crs_2056 <- "+proj=somerc +lat_0=46.9524055555556 +lon_0=7.43958333333333 +k_0=1 +x_0=2600000 +y_0=1200000 +ellps=bessel +towgs84=674.374,15.056,405.346,0,0,0,0 +units=m +vunits=m +no_defs"

# Manually create the EPSG:4326 CRS
crs_4326 <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"

# Transform the coordinates manually
switzerland <- st_transform(switzerland, crs = crs_4326)

# Verify the transformation
print(st_crs(switzerland))
print(st_bbox(switzerland))

# Plot the map - check the boundary map alone
ggplot() +
  geom_sf(data = switzerland, fill = NA, color = "black") +
  theme_minimal() +
  labs(title = "Swiss Cantons Outline Map in WGS84")


##climate----
#convert SpatRaster data to dataframes, so that ggplot2 can use them
Climate_grid = project(Climate_grid, "EPSG:4326")
df_Climate_grid = as.data.frame(Climate_grid, xy=TRUE, na.rm=TRUE)

climate_plot = ggplot() +
  geom_raster(data = df_Climate_grid, aes(x=x, y=y, fill=TmaxD_232)) +
  scale_fill_viridis_c() +
  theme_minimal()

climate_plot <- climate_plot +
  geom_sf(data = switzerland, fill = NA, color = "white", size = 0.5) +
  coord_sf()

climate_plot

ggsave("climate_plot.png", plot = climate_plot,
       path = "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/output/figures",
       width = 6, height = 4, units = "in", dpi = 300)

##birds----
#define crs for bird data first (isn't defined in original dataset), 
#then convert crs to EPSG:4326
crs(Bird_grid) = "EPSG:21781"
Bird_grid = project(Bird_grid, "EPSG:4326")
Bird_grid = Bird_grid*2
df_Bird_grid = as.data.frame(Bird_grid, xy=TRUE, na.rm=TRUE)
# df_Bird_grid$amsel2 = df_Bird_grid$amsel*2
#(bird data *2 because original data is a count of nesting pairs)

bird_plot = ggplot() +
  geom_raster(data = df_Bird_grid, aes(x=x, y=y, fill=Birds)) +
  scale_fill_viridis_c() +
  theme_minimal()

#add Swiss outline

bird_plot <- bird_plot +
  geom_sf(data = switzerland, fill = NA, color = "white", size = 0.5) +
  coord_sf()

bird_plot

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

#3.remove outliers, and optionally select only a sample of the data (e.g. 1:1000)
Horse_grid_plot=df_Horse_grid[Horse_grid$Coordinate.X.AH.CUR>=1000000,]
Horse_grid_plot=Horse_grid_plot[1:nrow(Horse_grid_plot),]

###preparing for plot----
#First convert to an sf object and specify the crs. Then, we need to make it
#into a raster (directly harmonise it with climate data) and make a plot using
#ggplot.

geom_horse=st_as_sf(Horse_grid_plot,coords = c("Coordinate.Y.AH.CUR","Coordinate.X.AH.CUR"),crs=2056)
geom_horse = st_transform(geom_horse, "EPSG:4326")

#3.Harmonise datasets----

##Rasterize & plot horse data----
#First rasterize horse data (it is still a dataframe with individual horse); 
#then, convert the rasterized form back into a dataframe, so that you can
#plot the data (denisties per pixel, rather than individual horses). Here, I 
#have plotted the log of horse count, because it's easier to interpret on map.

harmonised_horse <- terra::rasterize(geom_horse, Climate_grid, fun = "count")

df_Horse_grid = as.data.frame(harmonised_horse, xy=TRUE, na.rm=TRUE)

horse_plot = ggplot() +
  geom_raster(data = df_Horse_grid, aes(x=x, y=y, fill= log(count))) +
  scale_fill_viridis_c() +
  theme_minimal()

horse_plot <- horse_plot +
  geom_sf(data = switzerland, fill = NA, color = "black", size = 0.5, linewidth = 1) +
  coord_sf()


horse_plot

ggsave("horse_plot.png", plot = horse_plot,
       path = "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/output/figures",
       width = 6, height = 4, units = "in", dpi = 300)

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

terra::writeRaster(Climate_grid, "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/climate_R0.tif", overwrite=TRUE)
terra::writeRaster(harmonised_bird, "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/bird_R0.tif", overwrite=TRUE)
terra::writeRaster(harmonised_horse, "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/horse_R0.tif", overwrite=TRUE)

