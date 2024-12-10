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

#ADD THIS IN LATER, BELOW:
Climate_grid_2030 = rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/climate/2030-2040/CH2018_2030_2040_avgr.nc")
ref_grid = Climate_grid_2030

#1.Import data----

#import datasets (the print each time is optional)


#THIS CAN BE DELETED LATER - I used this to calcualte average from max min meteosuisse data, before I had the TabsD dataset.
# Climate_grid_max=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/climate/2022/TmaxD_ch01r.swiss.lv95_202201010000_202212310000.nc")
# Climate_grid_min=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/climate/2022/TminD_ch01r.swiss.lv95_202201010000_202212310000.nc")
# 
# # Calculate the average for corresponding layer
#Climate_grid_2022 <- (Climate_grid_max + Climate_grid_min) / 2

Climate_grid_18_23 = rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/climate/daily_temp_2018_2023.nc")
#check that you have the correct year, as the original contained years 2023 and 2022
time(Climate_grid_18_23)

#Climate_grid

#load bird data:
amsel=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/birds/amsel.tif")
elster=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/birds/elster.tif")
haussperling=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/birds/haussperling.tif")
stockente=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/birds/stockente.tif")
nebelkraehe=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/birds/nebelkrähe.tif")


# #use these bird date if limiting to nest season:
# amsel=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/nest_amsel.tif")
# elster=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/nest_elster.tif")
# haussperling=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/nest_hauss.tif")
# stockente=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/nest_stock.tif")
# nebelkraehe=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/nest_nebel.tif")

Bird_grid = amsel+elster+haussperling+stockente+nebelkraehe
varnames(Bird_grid) = "Birds"
names(Bird_grid) ="Birds"

rm(amsel, elster, haussperling, stockente, nebelkraehe)

#Bird_grid

Horse_grid=read.csv2("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/Horses_CH.csv")
#Horse_grid

#2.Descriptives maps----

library(ggplot2)
library(sf)

#in all cases, convert datasets to the same crs first (EPSG:4326)

##swiss borders----

# Read the shapefile and make it valid
#(becasue there were issues with the geometry before)
switzerland <- st_read("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp")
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
Climate_grid_18_23 = project(Climate_grid_18_23, "EPSG:4326")
df_Climate_grid_18_23 = as.data.frame(Climate_grid_18_23, xy=TRUE, na.rm=TRUE)

climate_plot_18_23 = ggplot() +
  geom_raster(data = df_Climate_grid_18_23, aes(x=x, y=y, fill=daily_temp_2018_2023_170)) +
  scale_fill_viridis_c() +
  theme_minimal()

climate_plot_18_23 <- climate_plot_18_23 +
  geom_sf(data = switzerland, fill = NA, color = "white", size = 0.5) +
  coord_sf()

climate_plot_18_23

#resample according to 2030 grid, for the R0 calculation later
Climate_grid_18_23 <- resample(Climate_grid_18_23, ref_grid, method="average")

ggsave("climate_plot_18_23.png", plot = climate_plot_18_23,
       path = "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/figures",
       width = 6, height = 4, units = "in", dpi = 300)

##birds----
#define crs for bird data first (isn't defined in original dataset), 
#then convert crs to EPSG:4326
crs(Bird_grid) = "EPSG:21781"
Bird_grid = project(Bird_grid, "EPSG:4326")
Bird_grid = Bird_grid*2
df_Bird_grid = as.data.frame(Bird_grid, xy=TRUE, na.rm=TRUE)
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
       path = "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/figures",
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
#First rasterize horse data (it is still a dataframe with individual horses); 
#then, convert the rasterized form back into a dataframe, so that you can
#plot the data (densities per pixel, rather than individual horses). Here, I 
#have plotted the log of horse count, because it's easier to interpret on the map.

harmonised_horse <- terra::rasterize(geom_horse, ref_grid, fun = "count")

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
       path = "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/figures",
       width = 6, height = 4, units = "in", dpi = 300)

##Resample bird data----
#this is not necessary for the horse data, because we already pixellated it
#according to the same pixels as in climate data.
#Resample uses a sum approach - a method to harmonise the pixels. Sum will add
#together the values for all the parts of pixels contained within the
#destination pixel
#Use terra package to resample, example: 
#resampled_raster <- resample(input_raster, y=template_raster, method="sum")

harmonised_bird = resample(Bird_grid, y=ref_grid, method="sum")

##Resample mosquito---- 
#NO NEED, becuase already compatible with ref_grid!
M_adult_18_23 <- rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/M_adult_18_23.tif")

# #but you could use this to resample:
# harmonised_mosquito_18_23 <- resample(M_adult_18_23, y=ref_grid, method="sum")
# #and this to check if it matches with ref_grid
# print(paste("CRS match:", crs(M_adult_18_23) == crs(ref_grid)))
# print(paste("Extent match:", ext(M_adult_18_23) == ext(ref_grid)))
# print(paste("Resolution match:", all(res(M_adult_18_23) == res(ref_grid))))

plot(M_adult_18_23[[100]])

#the two lines below check that you haven't lost any data from the resample
global(harmonised_bird, sum, na.rm=TRUE)
global(Bird_grid, sum, na.rm=TRUE)

##export hamonised datasets

terra::writeRaster(Climate_grid_18_23, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/harmonised_climate_18_23.tif", overwrite=TRUE)
terra::writeRaster(harmonised_bird, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/harmonised_bird.tif", overwrite=TRUE)
terra::writeRaster(harmonised_horse, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/harmonised_horse.tif", overwrite=TRUE)
terra::writeRaster(M_adult_18_23, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/harmonised_mosquito.tif", overwrite=TRUE)

