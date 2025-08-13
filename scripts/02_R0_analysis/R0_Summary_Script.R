# ------------------------------------------------------------------------------
# Script:     R0_Summary_Script.R
# Author:     Reda Zahri
# Date:       July 2025
# Description:
#   - Compute and summarize R0 for WNV under current and future conditions
#   - Uses modular functions from 00_utils/02_R0_Summary_Function.R
# ------------------------------------------------------------------------------

## Initialisation
library(terra)
library(ggplot2)
library(future)
library(lubridate)
library(sf)
library(magick)
library(exactextractr)
library(dplyr)

#set working directory to project folder
setwd("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/")

#to optimise memory usage:
terraOptions(memfrac = 0.2, memmax = 2, tempdir = "H:/")# This limits usage to 20% of RAM and max 2GB.

#source external functions for loading data, computing R0, summarizing and plotting
source("scripts/00_utils/02_R0_Summary_Function.R")


### 1) R0 Summary analysis ####

# --- current period inputs (2004-2023) ---
#setting the appropriate path
mosquito_path <- "data/processed/mosquito/mosquito_adults_2004_2023.nc"
temp_path <- "data/processed/temperature/temperature_2004_2023.nc"
bird_path <- "data/processed/birds/harmonised_bird.tif"
output_dir <- "output/02_R0_analysis/"
years_range <- "2004-2023"

#running the loading data function (take some time to import if big file as input)
data_loaded_04_23 <- load_data(mosquito_path, 
                               temp_path, 
                               bird_path)
gc()

#applying Di Pol et a. 2022 formula on basic reproduction number R0. Compute R0 raster for current period
R0_raster_04_23 <- compute_R0_raster(data_loaded_04_23$mosquito, 
                                     data_loaded_04_23$temperature, 
                                     data_loaded_04_23$bird)
gc()

#Saving the raster
writeRaster(R0_raster_04_23, filename = "output/02_R0_analysis/rasters/R0_per_day_04_23.tif", overwrite = TRUE)

#summarize in a list with $result, $sum, $avg on current period
R0_summary_04_23 <- summarise_R0(R0_raster_04_23)

#type = "sum" or "avg" for plotting different plot, saving if output_path mentioned, otherwise only plotting
plot_summary_R0(R0_summary_04_23, 
                years_range, 
                type = "avg",
                output_path = paste0(output_dir, "figures/pixel/", "R0_summary_04_23.png"))



# --- future period inputs (2030-2039 RCP scenarios) ---
#setting the three RCPs to extract afterwards corresponding input mosquito and temperature files
rcp_scenarios <- c("RCP26", "RCP45", "RCP85")
years_range_rcp <- "2030-2039"

#lists to stack the results
data_loaded_rcp <- list()
R0_raster_rcp <- list()
R0_summary_rcp <- list()

for (rcp in rcp_scenarios) {
  #dynamic path for input mosquito and temperature data 
  mosquito_path_rcp <- paste0("data/processed/mosquito/mosquito_adults_2030_2039_", rcp, ".nc")
  temp_path_rcp <- paste0("data/raw/climate/current_model/CH2018_2030_2040_avgr_", rcp, ".nc")
  print(c(mosquito_path_rcp, temp_path_rcp))
  
  #running the loading data function (take some time to import if big file as input)
  data_loaded_rcp[[rcp]] <- load_data(
    mosquito_path = mosquito_path_rcp,
    temperature_path = temp_path_rcp,
    bird_path = bird_path
  )
  
  #applying Di Pol et a. 2022 formula on basic reproduction number R0. Compute R0 raster for each RCP scenario
  R0_raster_rcp[[rcp]] <- compute_R0_raster(
    mosquito_adults = data_loaded_rcp[[rcp]]$mosquito,
    temp_raster = data_loaded_rcp[[rcp]]$temperature,
    bird_raster = data_loaded_rcp[[rcp]]$bird
  )
  #saving each RCP raster
  writeRaster(R0_raster_rcp[[rcp]], filename = paste0("output/02_R0_analysis/rasters/R0_per_day_", rcp, ".tif"), overwrite = TRUE)
  
  #summarize in a list with $result, $sum, $avg on each RCP scenario
  R0_summary_rcp[[rcp]] <- summarise_R0(R0_raster_rcp[[rcp]])
  
  #type = "sum" or "avg" for plotting different plot, saving if output_path mentionned, otherwise only plotting
  plot_summary_R0(
    R0_summary_rcp[[rcp]],
    years_range = years_range_rcp,
    type = "avg",
    output_path = paste0(output_dir, "figures/pixel/", "R0_summary_", rcp, ".png")
  )
}


### 2) Summary analysis by municipalities: cantons and communes ####
#setting path for cantons and communes SHP files
cantons_path <- "data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp"
communes_path <- "data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.shp"


# --- current period inputs (2004-2023) ---
#summarize by municipalities : either canton or communes
R0_stats_by_canton_04_23 <- R0_summary_by_location(cantons_path, R0_summary_04_23)
R0_stats_by_commune_04_23 <- R0_summary_by_location(communes_path, R0_summary_04_23)

#Find any communes with missing values - this happened because of overlap issues with Lac Léman
#First make a plot and then retrieve their names
ggplot(R0_stats_by_commune_04_23) +
  geom_sf(aes(fill = R0_sum)) +
  scale_fill_viridis_c(na.value = "grey90") +  # NA as light grey
  theme_minimal() +
  labs(fill = "R0 sum", title = "R0 Sum by Commune (Missing as Grey)")

missing_communes <- R0_stats_by_commune_04_23[is.na(R0_stats_by_commune_04_23$R0_sum), ]

# Make an index of all communes that touch (all touching geometries)
neighbor_idx <- st_touches(R0_stats_by_commune_04_23, R0_stats_by_commune_04_23)

#create a new 'clean' raster, then use a loop to replace Na values with
#the mean of the neighbouring communes.

R0_communes_clean <- R0_stats_by_commune_04_23

for (i in which(is.na(R0_stats_by_commune_04_23$R0_sum))) {
  # Get touching communes (indices)
  neighbors <- neighbor_idx[[i]]
  # Remove neighbors with missing R0
  valid_neighbors <- neighbors[!is.na(R0_stats_by_commune_04_23$R0_sum[neighbors])]
  # Compute average values and assign
  if (length(valid_neighbors) > 0) {
    R0_communes_clean$R0_sum[i] <- mean(R0_stats_by_commune_04_23$R0_sum[valid_neighbors], na.rm = TRUE)
    R0_communes_clean$R0_avg[i] <- mean(R0_stats_by_commune_04_23$R0_avg[valid_neighbors], na.rm = TRUE)
  }
}

#NO LONGER USE THE FOLLOWING METHOD - if we approximate using the cantonal average, we risk underestimating the risk for the NA communes.

# # For 4 communes (all in Lausanne), we get NAs value because of overlap issues with Léman lake
# R0_communes_clean <- R0_stats_by_commune_04_23
# R0_cantons <- R0_stats_by_canton_04_23
# 
# # Replace NaN values by the statistics of its Canton
# R0_communes_clean <- R0_communes_clean %>%
#   dplyr::rowwise() %>%
#   dplyr::mutate(
#     R0_sum = ifelse(is.na(R0_sum),
#                     R0_cantons$R0_sum[which(R0_cantons$KANTONSNUM == KANTONSNUM)],
#                     R0_sum),
#     R0_avg = ifelse(is.na(R0_avg),
#                     R0_cantons$R0_avg[which(R0_cantons$KANTONSNUM == KANTONSNUM)],
#                     R0_avg)
#   ) %>%
#   ungroup()
# 


#saving into shp files
st_write(R0_communes_clean, "output/02_R0_analysis/shapefiles/R0_summary_commune_04_23.shp", delete_layer = TRUE)
st_write(R0_stats_by_canton_04_23, "output/02_R0_analysis/shapefiles/R0_summary_canton_04_23.shp", delete_layer = TRUE)

#plotting and saving the plots, for both cantons and communes
plot_summary_by_location_R0(
  R0_stats_by_canton_04_23, "2004-2023", type = "avg",
  output_path = paste0(output_dir, "figures/cantons/","R0_summary_by_canton_04_23.png"))

plot_summary_by_location_R0(
  R0_communes_clean, "2004-2023", type ="avg", 
  output_path = paste0(output_dir, "figures/communes/","R0_summary_by_commune_04_23.png")
)






# --- future period inputs (2030-2039 RCP scenarios) ---
#summarize by municipalities : either canton or communes
R0_stats_by_canton_rcp <- list()
R0_stats_by_commune_rcp <- list()
R0_communes_clean_rcp <- list()

#plotting and saving the plots, for both cantons and communes
for (rcp in rcp_scenarios) {
  R0_stats_by_canton_rcp[[rcp]] <- R0_summary_by_location(cantons_path, R0_summary_rcp[[rcp]])
  R0_stats_by_commune_rcp[[rcp]] <- R0_summary_by_location(communes_path, R0_summary_rcp[[rcp]])
  
  # For 4 communes (all in Lausanne), we get NAs value because of overlap issues with Léman lake
  R0_communes_clean[[rcp]] <- R0_stats_by_commune_rcp[[rcp]]
  
  # Replace NaN values by the statistics of its Canton
  R0_communes_clean[[rcp]] <- R0_communes_clean[[rcp]] %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      R0_sum = ifelse(is.na(R0_sum),
                      R0_stats_by_canton_rcp[[rcp]]$R0_sum[which(R0_stats_by_canton_rcp[[rcp]]$KANTONSNUM == KANTONSNUM)],
                      R0_sum),
      R0_avg = ifelse(is.na(R0_avg),
                      R0_stats_by_canton_rcp[[rcp]]$R0_avg[which(R0_stats_by_canton_rcp[[rcp]]$KANTONSNUM == KANTONSNUM)],
                      R0_avg)
    ) %>%
    ungroup()
  
  plot_summary_by_location_R0(
    R0_stats_by_canton_rcp[[rcp]], years_range_rcp, type = "avg", 
    output_path = paste0(output_dir, "figures/cantons/", "R0_summary_by_canton_", rcp, ".png")
  )
  
  plot_summary_by_location_R0(
    R0_communes_clean[[rcp]], years_range_rcp, type = "avg", 
    output_path = paste0(output_dir, "figures/communes/", "R0_summary_by_commune_", rcp, ".png")
  )
}
