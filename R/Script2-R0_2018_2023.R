#Information----

#Title: "Script2-R0 Risk map"
#Author: Giulia Savioli & Lilian Goepp 
#Date: June 2024

##Goals----
# To create a risk map of Switzerland for West Nile Virus, based on R0.

##Data Sources----
#equations for R0 and temperature dependent variable from Di Pol et al. 2022

rm(list = ls())
gc()

#Install packages----
#install.packages("terra")
#install.packages("sf")
#install.packages("tmap")
#install.packages("viridis")
#install.packages("ggplot2")
#install.packages("exactextractr")
#install.packages("dplyr")


library(terra)
library(raster)
library(sf)
library(ggplot2)

#1.Import mosquito and bird data----
M = 400
B = rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/harmonised_bird.tif")

# pour éviter B=0 division par zero on dit 
#B=400

#2.Define bird dependant variables----
pb = 0.81 #
rb = 0.19

#3. Calculate R0----

##i.Import climate data----
temp_raster <- rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/harmonised_climate_18_23.tif")

# Define an object for dates, so that I can filter out the nesting season
dates <- time(temp_raster)

##ii. Set up and run loop----

#Create an empty raster to store results, with the same extent and resolution as the input
R0_result_raster <- rast(temp_raster)

# Get the number of layers (days) in your raster
n_days <- nlyr(temp_raster)

# Loop through each day

#for (day in 1:n_days) {
#  print(day)
#}

for (day in 1:n_days) {
  print("--------------------")
  print(day)
  
  current_date <- as_date(dates[day])
  
  # Check if the current date is within the specified range for any year
  is_in_range <- (month(current_date) > 10 | month(current_date) < 4 | 
                 (month(current_date) == 10 & day(current_date) == 15) |
                 (month(current_date) == 4 & day(current_date) <= 15))
  
  if(is_in_range) {
      # Extract the temperature data for the current day
      daily_temp <- temp_raster[[day]]
      print(daily_temp)
      # Temperature dependent variables
      # using the max(x,0) function returns 0 for any negative values. 
      
      #Quadratic: f(T) = -q(T-Tmin)(T-Tmax) - used for at and EIPt
      #Linear: f(T) = -qT + c - used for 1/mt
      #Brière: f(T) = qT(T-Tmin)*sqrt(Tmax-T) - used for bt, ct.
      #in all cases T is the temperature data from climate_R0
      
      at = max(-6.74*10^-5*(daily_temp-8.72)*(daily_temp-250.6),0)
      print(paste("at = ", at))
      bct = max(1.03*10^-3 * daily_temp*(daily_temp-14.02)*sqrt(34.76-daily_temp),0)
      mt = max(1/(-5.24*daily_temp + 178.32),0)
      EIPt = max(-0.14*(daily_temp-5.43)*(daily_temp-34.36),0)
      
      R0 = ifel(B == 0, 0, ((at^2*pb*bct*exp(-mt*EIPt)*M)/(rb*B*mt))^0.5)
    
      
      # Store the result in the corresponding layer of the result raster
      R0_result_raster[[day]] <- R0
  }
  
  # else {
  #     # Set R0 to 0 for dates outside the specified range
  #     R0_result_raster[[day]] <- 0
  # }
  
  # Print progress
  if (day %% 10 == 0) {
    cat("Processed day", day, "of", n_days, "/n")
  }
}

#4.Risk map----

##i.Summarise R0----

#Make it binary
binary_R0_result <- ifel(R0_result_raster >= 1, 1, 0)

#Sum across all layers
sum_rasterR0_18_23 = sum(binary_R0_result, na.rm = TRUE)
sum_rasterR0_18_23 = sum_rasterR0_18_23/6

plot(sum_rasterR0_2022, main = "Number of days for which R0 is >= 1, year 2022")

#save it for the comparison later
terra::writeRaster(sum_rasterR0_2022, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/sum_rasterR0_2022.tif", overwrite=TRUE)


##ii.Make and export Risk plot----

#import outline map of CH
# Read the shapefile and make it valid
#(because there were issues with the geometry before)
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

#make the Risk plot to be exported

df_sum_raster_2022 = as.data.frame(sum_rasterR0_2022, xy=TRUE, na.rm=TRUE)

R0_plot_2022 = ggplot() +
  geom_raster(data = df_sum_raster_2022, aes(x=x, y=y, fill=sum)) +
  scale_fill_viridis_c() +
  theme_minimal()

R0_plot_2022 <- R0_plot_2022 +
  geom_sf(data = switzerland, fill = NA, color = "white", size = 0.5) +
  coord_sf()

R0_plot_2022 = R0_plot_2022 +
  ggtitle("Number of days for which R0 is >= 1, year 2022")+
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )+
  labs(x="", y="")

R0_plot_2022

ggsave("R0_plot_2022.png", plot = R0_plot_2022,
       path = "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/figures",
       width = 6, height = 4, units = "in", dpi = 300)

# #5. Risk communes----

library(exactextractr)

#load the shapefile for communes
communes = st_read("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.shp")

# Read the raster
communes <- st_make_valid(communes)
communes <- st_transform(communes, crs = crs_4326)

print(st_crs(communes))
print(st_bbox(communes))

# Extract the max raster values for each polygon - using the maxm because
#you want to ensure all risk areas are shown (don't want to lose any)
max_values <- exact_extract(sum_rasterR0_2022, communes, 'max')

# Combine extracted values with commune data
communes$RasterValue <- max_values

# Convert to a data frame for writing to Excel
communes_df <- as.data.frame(communes)

library(dplyr)

communes_df <- select(communes_df, KANTONSNUM, NAME, RasterValue)

# Write to Excel

write.csv(communes_df, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/tables/R0_sum_per_commune_2022.csv")

