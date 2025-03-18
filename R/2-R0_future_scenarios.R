#Information----

#Title: "Script2-R0 Risk map"
#Author: Giulia Savioli & Lilian Goepp 
#Date: June 2024

##Goals----
# To create a risk map of cantons for West Nile Virus, based on R0.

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
#install.packages("future")
#install.packages("lubridate")
#install.packages("magick")



library(terra)
library(raster)
library(sf)
library(ggplot2)
library(future)
library(lubridate)

#1.Import mosquito and bird data----
mosquito = rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/harmonised_mosquito.tif")
mosquito <- mosquito[[1:365]]

B= rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/harmonised_bird.tif")

#calculate sqrt(M/B), to be used in R0 equation
invB <- ifel(B<1, 0, 1/B)

MB_ratio <- sqrt(mosquito*invB)

#2.Define bird dependant variables----
pb = 0.81 #
rb = 0.19

#3. Calculate R0----

##i.Import climate data----
temp_raster <- rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/climate/new_climate_scenarios_avg_yr/CH2018_2030_2040_avgr_RCP26.nc")
temp_raster <- rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/harmonised_climate_18_23.tif")
temp_raster=temp_raster[[1:365]]

##ii. Set up and run loop----

#Create an empty raster to store results, with the same extent and resolution as the input
R0_result_raster <- rast(temp_raster)

# Get the number of layers (days) in your raster
n_days <- nlyr(temp_raster)

#try this instead of a loop----

# Enable parallel processing
plan(multisession)

calc_R0_psi <- function(x, pb, rb) {
  #create a vector called result, filled with NaN, with same length as x
  result <- rep(NA, length(x))
  #create an object "valid" for all non-NaN or NA values
  valid <- !is.na(x) & !is.nan(x) #& is.finite(x)
  
  at <- pmax(-6.74e-5 * (x - 8.72) * (x - 250.6), 0)
  bct <- pmax(1.03e-3 * x * (x - 14.02) * sqrt(pmax(34.76 - x, 0)), 0)
  mt <- pmax(1 / (-5.24 * x + 178.32), 0)
  EIPt <- pmax(-0.14 * (x - 5.43) * (x - 34.36), 0)
  
  result <- sqrt((at^2 * pb * bct * exp(-mt * EIPt)) / (rb * mt))
  result[!valid] <- NA
  
  return(result)
}

# Set up parallel processing
terraOptions(memfrac=0.8, verbose=TRUE)

# Process the raster
R0_psi <- app(temp_raster, fun = calc_R0_psi, cores = 10, pb = pb, rb = rb)

#some games....----
# R0_result_raster <- rast(temp_raster)
# silly_test <- rast(temp_raster[[1]])
# plot(temp_raster)
# values(silly_test) <- sample(rand_numb, ncell(silly_test), replace = TRUE)
# plot(silly_test, main='Just testing...')
# temp_raster <- silly_test
# 
# 
# R0_mans_stupid_test_raster <- rast(temp_raster)
# rand_numb <- c(0,25)
# print(rand_numb)
# values(R0_mans_stupid_test_raster) <- sample(rand_numb, ncell(R0_mans_stupid_test_raster), replace = TRUE)
# print(R0_mans_stupid_test_raster)
# plot(R0_mans_stupid_test_raster[[1]], main='Just testing...')



# # Loop through each day
# for (day in 1:n_days) {
# 
#   # Extract the temperature data for the current day
#   daily_temp <- temp_raster[[day]]
#   # Temperature dependent variables
#   # using the max(x,0) function returns 0 for any negative values. 
#   
#   #Quadratic: f(T) = -q(T-Tmin)(T-Tmax) - used for at and EIPt
#   #Linear: f(T) = -qT + c - used for 1/mt
#   #Brière: f(T) = qT(T-Tmin)*sqrt(Tmax-T) - used for bt, ct.
#   #in all cases T is the temperature data from climate_R0
#   
#   at = max(-6.74*10^-5*(daily_temp-8.72)*(daily_temp-250.6),0)
#   bct = max(1.03*10^-3 * daily_temp*(daily_temp-14.02)*sqrt(34.76-daily_temp),0)
#   mt = max(1/(-5.24*daily_temp + 178.32),0)
#   EIPt = max(-0.14*(daily_temp-5.43)*(daily_temp-34.36),0)
#  
#   R0_psi = sqrt((at^2*pb*bct*exp(-mt*EIPt))/(rb*mt))
#    
#   # Store the result in the corresponding layer of the result raster
#   R0_result_raster[[day]] <- R0_psi
#   
#   # Optional: Print progress
#   if (day %% 10 == 0) {
#     cat("Processed day", day, "of", n_days, "/")
#   }
# }

#Finish calculating R0
R0_result_raster <- R0_psi*MB_ratio

#4.Risk map----

##i.Summarise R0----

#Make it binary
binary_R0_result <- ifel(R0_result_raster >= 1, 1, 0)

##gif----
#firstcreate plots to be turned into a gif
#first reassign dates:
dates <- seq(as.Date("2018-01-01"), as.Date("2018-12-31"), by = "day")
time(binary_R0_result) <- dates

plot(binary_R0_result[[200]])

# Create a vector of year-mpnth identities
months <- format(dates, "%Y-%m")

# Aggregate by month
monthly_raster <- tapp(binary_R0_result, index = months, fun = sum, na.rm = TRUE)

# Set layer names to year-month
names(monthly_raster) <- unique(months)
plot(monthly_raster[[5]])
df_test <- as.data.frame(monthly_raster[[5]])

R0_gif_test = ggplot() +
  geom_raster(data = df_test, aes(x=x, y=y, fill=sum)) +
  scale_fill_viridis_c() +
  theme_minimal()

#create a dataframe from monthly raster
R0_df <- as.data.frame(monthly_raster, xy =TRUE)

#then, ensure the scale remains the same between all the plots for different layers (allows comaprison)
global_min <- min(R0_df[,3:ncol(R0_df)], na.rm = TRUE)
global_max <-  max(R0_df[,3:ncol(R0_df)], na.rm = TRUE)

#create plot function
plot_layer <- function(df, column_name) {
  ggplot(df, aes(x = x, y = y, fill = .data[[column_name]])) +
    geom_tile() +
    scale_fill_viridis_c(limits = c(0, global_max), name = "n days") +
    theme_minimal() +
    labs(title = column_name)
}

#create individual plots for each week of data
unlink("gif_plots", recursive = TRUE)
dir.create("gif_plots")
for (i in 3:ncol(R0_df)) {
  column_name <- names(R0_df)[i]
  p <- plot_layer(R0_df, column_name)
  ggsave(paste0("gif_plots/plot_", sprintf("%04d", i-2), ".png"), p, width = 6, height = 4)
  
  if((i-2) %% 10 == 0) print(paste("Processed", i-2, "out of", ncol(R0_df)-2, "layers"))
}


#create the gif using the magick package
library(magick)

plot_list <- list.files("gif_plots/", pattern = "*.png", full.names = TRUE) %>% 
  lapply(image_read)

gif <- image_join(plot_list) %>% 
  image_animate(fps=10)


# Not working
# image_files <- list.files("gif_plots", pattern = "*.png", full.names = TRUE)
# images <- image_read(image_files)
# gif <- image_join(images) %>% image_animate(fps = 10)
# image_write(gif, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/R0_animation-gif")


filenames <- paste0("gif_plots/plot_000", 1:9, ".png")

filenames <- append(filenames, paste0("gif_plots/plot_00", 10:72, ".png"))

m <- magick::image_read(filenames[1])

for (i in 1:72) {
  m <- c(m, magick::image_read(filenames[i]))
}
m_animated <- magick::image_animate(m, fps = 4, loop = 1, dispose = "previous")

magick::image_write(m_animated, "movie4.gif")

unlink("gif_plots", recursive = TRUE)


##finish risk map----

#Sum across all layers
sum_rasterR0_18_23 = sum(binary_R0_result, na.rm = TRUE)
n_yrs <- nlyr(R0_result_raster)/365
avg_sum_R0_18_23 = sum_rasterR0_18_23/n_yrs


plot(sum_rasterR0_18_23, main = "Number of days for which R0 is >= 1, years 2018-2023")

plot(avg_sum_R0_18_23, main = "Average number of days per year for which R0 is >= 1, years 2018-2023")

#save it for the comparison later
terra::writeRaster(avg_sum_R0_18_23, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/avg_sum_R0_18_23.tif", overwrite=TRUE)


##ii.Make and export Risk plot----

#import outline map of CH
# Read the shapefile and make it valid
#(because there were issues with the geometry before)
cantons <- st_read("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp")
cantons <- st_make_valid(cantons)

switzerland <- st_read("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_LANDESGEBIET.shp")
switzerland <- st_make_valid(switzerland)

# Manually create the EPSG:2056 CRS
crs_2056 <- "+proj=somerc +lat_0=46.9524055555556 +lon_0=7.43958333333333 +k_0=1 +x_0=2600000 +y_0=1200000 +ellps=bessel +towgs84=674.374,15.056,405.346,0,0,0,0 +units=m +vunits=m +no_defs"

# Manually create the EPSG:4326 CRS
crs_4326 <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"

# Transform the coordinates manually
cantons <- st_transform(cantons, crs = crs_4326)

# Verify the transformation
print(st_crs(cantons))
print(st_bbox(cantons))

#make the Risk plot to be exported

df_sum_raster_18_23 = as.data.frame(sum_rasterR0_18_23, xy=TRUE, na.rm=TRUE)

R0_plot_18_23 = ggplot() +
  geom_raster(data = df_sum_raster_18_23, aes(x=x, y=y, fill=sum)) +
  scale_fill_viridis_c() +
  theme_minimal()

R0_plot_18_23 <- R0_plot_18_23 +
  geom_sf(data = cantons, fill = NA, color = "grey", size = 0.5) +
  coord_sf()

R0_plot_18_23 <- R0_plot_18_23 +
  geom_sf(data = switzerland, fill = NA, color = "black", size = 1.0) +
  coord_sf()

R0_plot_18_23 = R0_plot_18_23 +
  ggtitle(bquote("Number of days for which" ~ R[0] >= 1 ~ ", years 2018-2023"))+
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 12)
  )+
  labs(x="", y="")

R0_plot_18_23

ggsave("R0_plot_18_23.png", plot = R0_plot_18_23,
       path = "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/figures",
       width = 6, height = 4, units = "in", dpi = 500)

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
max_values <- exact_extract(sum_rasterR0_18_23, communes, 'max')

# Combine extracted values with commune data
communes$RasterValue <- max_values

# Convert to a data frame for writing to Excel
communes_df <- as.data.frame(communes)

library(dplyr)

communes_df <- select(communes_df, KANTONSNUM, NAME, RasterValue)

# Write to Excel

write.csv(communes_df, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/tables/R0_sum_per_commune_18_23.csv")

