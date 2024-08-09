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

library(terra)
library(raster)

#1.Import mosquito and bird data----
M = 400
B = rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/bird_R0.tif")

# pour éviter B=0 division par zero on dit 
#B=400

#2.Define bird dependant variables----
pb = 0.81 #
rb = 0.19

#3. Calculate R0----

##i.Import climate data----
temp_raster <- rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/climate_R0.tif")

##ii. Set up and run loop----

#Create an empty raster to store results, with the same extent and resolution as the input
R0_result_raster <- rast(temp_raster)
#R0_result_boolean = rast(temp_raster)
#R0_sum = rast(temp_raster)

# Get the number of layers (days) in your raster
n_days <- nlyr(temp_raster)

# Loop through each day
for (day in 1:n_days) {
  # Extract the temperature data for the current day
  daily_temp <- temp_raster[[day]]
  
  # Temperature dependent variables
  # using the max(x,0) function returns 0 for any negative values. 
  #change to Kelvin?? to stop neg values
  
  #Quadratic: f(T) = -q(T-Tmin)(T-Tmax) - used for at and EIPt
  #Linear: f(T) = -qT + c - used for 1/mt
  #Brière: f(T) = qT(T-Tmin)*sqrt(Tmax-T) - used for bt, ct.
  #in all cases T is the temperature data from climate_R0
  
  at = max(-6.74*10^-5*(daily_temp-8.72)*(daily_temp-250.6),0)
  bct = max(1.03*10^-3 * daily_temp*(daily_temp-14.02)*sqrt(34.76-daily_temp),0)
  mt = max(1/(-5.24*daily_temp + 178.32),0)
  EIPt = max(-0.14*(daily_temp-5.43)*(daily_temp-34.36),0)
  
  #Dumb waay R0, Guy's idea = ((at^2*pb*bct*exp(-mt*EIPt)*M)/(rb*(B+0.00000000000000001)*mt))^0.5
  R0 = ifel(B == 0, 0, ((at^2*pb*bct*exp(-mt*EIPt)*M)/(rb*B*mt))^0.5)
  
  # Store the result in the corresponding layer of the result raster
  R0_result_raster[[day]] <- R0
  
  # Optional: Print progress
  if (day %% 10 == 0) {
    cat("Processed day", day, "of", n_days, "\n")
  }
}

#4.Risk map----

##i.Summarise R0----

#Make it binary
binary_R0_result <- ifel(R0_result_raster >= 1, 1, 0)

#Sum across all layers
sum_raster = sum(binary_R0_result, na.rm = TRUE)

plot(sum_raster, main = "Number of days for which R0 is >= 1")

##ii.Make and export Risk plot----


#import outline map of CH
# Read the shapefile and make it valid
#(because there were issues with the geometry before)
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

#make the Risk plot to be exported

df_sum_raster = as.data.frame(sum_raster, xy=TRUE, na.rm=TRUE)

R0_plot = ggplot() +
  geom_raster(data = df_sum_raster, aes(x=x, y=y, fill=sum)) +
  scale_fill_viridis_c() +
  theme_minimal()

R0_plot <- R0_plot +
  geom_sf(data = switzerland, fill = NA, color = "white", size = 0.5) +
  coord_sf()

R0_plot = R0_plot +
  ggtitle("Number of days for which R0 is >= 1")+
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )+
  labs(x="", y="")

R0_plot

ggsave("R0_plot.png", plot = R0_plot,
       path = "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/output/figures",
       width = 6, height = 4, units = "in", dpi = 300)
