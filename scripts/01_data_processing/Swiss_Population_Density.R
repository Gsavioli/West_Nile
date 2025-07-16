#### Master's thesis R code
#### Reda Zahri 17.03.25
rm(list=ls())
####Geo grid 2x2km, population density and postal codes

##Modules
#install.packages("terra")
library(terra)
library(dplyr)
library(ggplot2)
library(ncdf4)
library(geodata)
library(stringr)
library(exactextractr)
library(sf)
setwd("~/Uni/Master/Fourth Semester/Master Thesis/Code")

#Adding data
shp_path_postal_code<-"Data/postal_codes_SHP/AMTOVZ_ZIP.shp"
postal_code_shp<-vect(shp_path_postal_code)
human_demography_2023<-read.csv("Data/human_demography_2023_csv.csv", skip = 2, encoding = "UTF-8")
max_temp_nc<-rast("Data/mini_2010_2025_max_temp.nc")


###Merging human density and postal code
###Treating human_demography
#get rid of the "switzerland" line which is not a postal code
#correct issues with encoding non ASC-II characters
human_demography_2023 <- human_demography_2023 %>%
  filter(Postal.code != "Switzerland") %>%
  filter(str_detect(Postal.code, "^[0-9]+$"))
human_demography_2023$Postal.code<-as.numeric(human_demography_2023$Postal.code)

#merging enclaves (separated polygons with the same postal code, e.g Fribourg Jura and Fribourg city)
postal_code_shp_merged <- aggregate(postal_code_shp, by = "ZIP4", fun = sum) ### 3194 rows

####merrging data
##first add postal code to the shp file
postal_code_shp_merged <- merge(postal_code_shp_merged, human_demography_2023, 
                         by.x = "ZIP4", by.y = "Postal.code", all.x = TRUE)
postal_code_shp_merged$Total <- as.numeric(gsub(" ", "", postal_code_shp_merged$Total))
#20 postal codes in SHP without any population Total so replace with the median
#postal_code_shp_merged$Total[is.na(postal_code_shp_merged$Total)] <- median(postal_code_shp_merged$Total, na.rm = TRUE)


#creating grid of 2x2km
# Define the raster extent and resolution
# Convert the shapefile to raster, using "human_density" as values
postal_code_shp_merged_proj <- project(postal_code_shp_merged, max_temp_nc)

pop_raster <-  rasterize(postal_code_shp_merged_proj, max_temp_nc, field = "Total", fun = "mean")


# Plot final raster
white_red <- colorRampPalette(c("grey", "red"))
png("Data/Outputs/Figures/population_count_2km.png", width=1200, height=1000)
plot(pop_raster, 
     main = "Population count per postal code (2x2 km)",
     col = white_red(100))
dev.off()

#saving raster
writeRaster(pop_raster, "Data/Outputs/Rasters/population_count_2km.tif", overwrite=T)


####trying to correct weird high densities
postal_code_shp_merged_proj$area_km2 <- expanse(postal_code_shp_merged_proj, unit="km")

postal_code_shp_merged_proj$pop_density <- postal_code_shp_merged_proj$Total/postal_code_shp_merged_proj$area_km2

pop_density <-  rasterize(postal_code_shp_merged_proj, max_temp_nc, field = "pop_density", fun = "mean")

png("Data/Outputs/Figures/sqrt_population_density_2km.png", width=1200, height=800)
plot((pop_density), 
     main = "Population density per postal code (2x2 km)",
     col = white_red(100))
dev.off()

writeRaster(pop_density, "Data/Outputs/Rasters/population_density_2km.tif", overwrite=T)
