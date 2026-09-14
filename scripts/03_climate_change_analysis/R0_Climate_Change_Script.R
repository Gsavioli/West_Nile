#BACKGROUND---------------------------------------------------------------------
# Script:     R0_Climate_Change_Script.R
# Author:     Reda Zahri, Giulia Savioli & Lilian Goepp
# Date:       July 2025, August 2026
# Description:
#   - Compute and analyse the trends of R0 over period of 2004-2023 and over future climate change RCP scenarios
#   - Uses modular functions from 00_utils/03_R0_Climate_Change_Function.R
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<

#0. Initialisation----
library(terra)
library(ggplot2)
library(exactextractr)
library(dplyr)
library(rasterVis)
library(RColorBrewer)
library(sf)


#set working directory to project folder
setwd("C:/Users/gs20v219/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

#source external functions for loading data, computing R0, summarizing and plotting
source("scripts/00_utils/03_R0_Climate_Change_Function.R")

#setting output directory to save results
output_dir <- "output/03_climate_change_analysis/"


#1. Climate change 10 year intervals----
#Analysing impact of climate change for 10-years period intervals

##a.Current period inputs (2004-2023)----
# setting initial values
start_date <- "2004-01-01"
end_date <- "2023-12-31"
years_range <- "2004-2023"
dates <- seq(as.Date(start_date), as.Date(end_date), by = "day")
R0_per_day_04_23 <- rast("output/02_R0_analysis/rasters/R0_per_day_04_23.tif")

#creating equally distant bins and create the difference of the two last bins
R0_bins_04_23 <- split_in_equal_bins(R0_per_day_04_23, dates)
diff_raster_04_23 <- diff_sum_r0_last_bins(raster_last_bin = R0_bins_04_23$raster_last_bin,
                                           raster_second_last_bin = R0_bins_04_23$raster_second_last_bin,
                                           dates_of_last_bin = R0_bins_04_23$dates_last_bin, 
                                           dates_of_second_last_bin = R0_bins_04_23$dates_second_last_bin ) #here 2 bins (2004-2013) - (2014-2023)

#saving diff raster for the historical period
writeRaster(diff_raster_04_23, filename = "output/03_climate_change_analysis/rasters/diff_raster_04_23.tif", overwrite = TRUE)

# plotting the results, 
plot_diff_raster(diff_raster_04_23,
                 output_path = paste0(output_dir, "figures/pixel/", "R0_avg_diff_23_14_vs_13_04.png"),
                 title = "",
                 legend_title = expression(Difference~"in"~Mean~Days~per~Year~with~R[0]~ ">= 1")
                 )

###computing the diff result per cantons and municipality (commune)
#setting path to swiss borders
cantons_path <- "data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp"
communes_path <- "data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.shp"

#computing
diff_canton <- diff_sum_by_location(cantons_path, diff_raster_04_23)
diff_communes <- diff_sum_by_location(communes_path, diff_raster_04_23)

#Check if all communes are valid (no missing values)
missing_communes <- diff_communes[is.na(diff_communes$R0_diff), ]
missing_communes$NAME

#4 communes are missing data, due to overlap issues with Lac Léman. Therefore,
# we instead assign them R0 summary values which are the average of the communes
# that they border.

# Index of touching geometries i.e. all communes that touch
neighbor_idx <- st_touches(diff_communes, diff_communes)

# Use loop to replace assign each missing commune the mean of its neighbours
diff_communes_clean <- diff_communes

for (i in which(is.na(diff_communes$R0_diff))) {
  # Get touching communes (indices)
  neighbors <- neighbor_idx[[i]]
  # Remove neighbours with missing R0
  valid_neighbors <- neighbors[!is.na(diff_communes$R0_diff[neighbors])]
  # Compute average values and assign
  if (length(valid_neighbors) > 0) {
    diff_communes_clean$R0_diff[i] <- mean(diff_communes$R0_diff[valid_neighbors], na.rm = TRUE)
    }
}

#saving into shp files
st_write(diff_communes_clean, "output/03_climate_change_analysis/shapefiles/diff_commune_04_23.shp", delete_layer = TRUE)
st_write(diff_canton, "output/03_climate_change_analysis/shapefiles/diff_canton_04_23.shp", delete_layer = TRUE)

#plotting and saving at municipality level
plot_diff_raster_by_location(diff_canton, 
                             output_path = paste0(output_dir, "figures/cantons/", "R0_avg_diff_23_14_vs_13_04_Canton.png"))
plot_diff_raster_by_location(diff_communes_clean,
                             output_path = paste0(output_dir, "figures/communes/", "R0_avg_diff_23_14_vs_13_04_Commune.png"))



##b. Future climate scenarios (2030-2039 RCP scenarios)----
# comparing the RCP scenarios (2039-2030) with the last 10-years interval (2023-2014)
#setting initial values
start_date_rcp <- "2030-01-01"
end_date_rcp <- "2039-12-31"
years_range_rcp <- "2030-2039"
dates_rcp <- seq(as.Date(start_date_rcp), as.Date(end_date_rcp), by = "day")
rcp_scenarios <- c("RCP26", "RCP45", "RCP85")

#create lists to stacks the results
R0_per_day_rcp <- list()
diff_raster_rcp <- list()
diff_canton_rcp <- list()
diff_communes_rcp <- list()
diff_communes_clean_rcp <- list()

#applying a for loop for each rcp scenario
for (rcp in rcp_scenarios) {
  #Load the raster respectively to the RCP scenario
  R0_per_day_rcp[[rcp]] <- rast(paste0("output/02_R0_analysis/rasters/R0_per_day_", rcp, ".tif"))
  
  #Calculate the diff between RCP period and the last 10-years interval
  diff_raster_rcp[[rcp]] <- diff_sum_r0_last_bins(raster_last_bin = R0_per_day_rcp[[rcp]],
                                                  raster_second_last_bin = R0_bins_04_23$raster_last_bin,
                                                  dates_of_last_bin = dates_rcp,
                                                  dates_of_second_last_bin = R0_bins_04_23$dates_last_bin)
  #saving the diff_rcp raster each time
  writeRaster(diff_raster_rcp[[rcp]], filename = paste0("output/03_climate_change_analysis/rasters/diff_raster_", rcp, ".tif"), overwrite = TRUE)
  
  #Save the figure
  plot_diff_raster(diff_raster_rcp[[rcp]],
                   output_path = paste0(output_dir, "figures/pixel/", "R0_avg_diff_39_30_vs_23_14_", rcp, ".png"),
                   title = "",
                   legend_title = expression(Difference~"in"~Mean~Days~per~Year~with~R[0]~ ">= 1")
  )
  

  #doing the analysis per municipality
  diff_canton_rcp[[rcp]] <- diff_sum_by_location(cantons_path, diff_raster_rcp[[rcp]])
  diff_communes_rcp[[rcp]] <- diff_sum_by_location(communes_path, diff_raster_rcp[[rcp]])
  
  # Index of touching geometries i.e. all communes that touch
  neighbor_idx <- st_touches(diff_communes_rcp[[rcp]], diff_communes_rcp[[rcp]])
  
  # Use loop to replace each missing commune the mean of its neighbours
  
  diff_communes_clean_rcp[[rcp]] <- diff_communes_rcp[[rcp]]
  
  for (i in which(is.na(diff_communes_clean_rcp[[rcp]]$R0_diff))) {
    # Get touching communes (indices)
    neighbors <- neighbor_idx[[i]]
    # Remove neighbours with missing R0
    valid_neighbors <- neighbors[!is.na(diff_communes_rcp[[rcp]]$R0_diff[neighbors])]
    # Compute average values and assign
    if (length(valid_neighbors) > 0) {
      diff_communes_clean_rcp[[rcp]]$R0_diff[i] <- mean(diff_communes_rcp[[rcp]]$R0_diff[valid_neighbors], na.rm = TRUE)
    }
  }
  
  #plotting and saving at municipality level
  plot_diff_raster_by_location(diff_canton_rcp[[rcp]],
                               output_path = paste0(output_dir, "figures/cantons/", "R0_avg_diff_39_30_vs_23_14_", rcp, "_Canton.png"))
  plot_diff_raster_by_location(diff_communes_clean_rcp[[rcp]], 
                               output_path = paste0(output_dir, "figures/communes/", "R0_avg_diff_39_30_vs_23_14_", rcp, "_Commune.png"))
  
}

#saving into shp files for the metadata
for (rcp in names(diff_communes_clean_rcp)) {
  st_write(
    diff_communes_clean_rcp[[rcp]],
    paste0(output_dir, "shapefiles/diff_commune_", rcp, ".shp"),
    delete_layer = TRUE
  )
}

#2. Negative difference communes----
#Some municipalities (communes) show a reduction in the number of days at risk in 2030-2039
#compared to 2014-2023. We investigate why this might be the case here.

#First, view the raster for one of the RCPs - here we use RCP26, as the best case scenario
#(further checks have shown that under RCP45 and 85, the negative communes are a subset of those found under RCP26)
plot_diff_raster_rcp <- ggplot(diff_communes_clean_rcp[["RCP26"]]) +
    geom_sf(aes(fill = R0_diff)) +
    scale_fill_gradient2(
      low = "blue", mid = "grey", high = "red",
      midpoint = 0,
      limits = c(-60, 60),
      oob = scales::squish
    ) +
    labs(
      title = "Difference in R0 days",
      fill = "R0_diff",
        ) +
    theme_minimal()

#extract the communes with negative differences
neg_communes <- diff_communes_clean_rcp[["RCP26"]][diff_communes_clean_rcp[["RCP26"]]$R0_diff<0, ]

print(neg_communes[, c("NAME", "R0_diff")])

#save and continue the analysis in a different script (see : scripts/"R0_negative_differences_investigation.R")
st_write(neg_communes, paste0(output_dir,"/shapefiles/negative_R0_difference_communes.shp"), append = FALSE)

#3.Yearly Trend in R0----
#Analysing the yearly trend of R0 using linear regression

##a. current period inputs (2004-2023)----
# first, stacking the sum of R0 per year
R0_per_year_04_23 <- sum_r0_per_year(R0_per_day_04_23, dates)
# Doing the linear regression
trend_stats_04_23 <- calculate_trend_stats(R0_per_year_04_23)
# plotting only the slope of linear regression
plot_trend_raster(trend_stats_04_23$slope,
            output_path = paste0(output_dir, "figures/trend/", "R0_trends_04_23.png"))

# Analysing the yearly trend per municipality
# Apply function to summarise it per location
commune_trend <- R0_trend_by_location(communes_path, trend_stats_04_23)
canton_trend <- R0_trend_by_location(cantons_path, trend_stats_04_23)

commune_trend_clean <- commune_trend

for (i in which(is.na(commune_trend$R0_slope))) {
  # Get touching communes (indices)
  neighbors <- neighbor_idx[[i]]
  # Remove neighbours with missing R0
  valid_neighbors <- neighbors[!is.na(commune_trend$R0_slope[neighbors])]
  # Compute average values and assign
  if (length(valid_neighbors) > 0) {
    commune_trend_clean$R0_slope[i] <- mean(commune_trend$R0_slope[valid_neighbors], na.rm = TRUE)
  }
}

#saving into shp files
st_write(commune_trend_clean, "output/03_climate_change_analysis/shapefiles/trend_commune_04_23.shp", delete_layer = TRUE)
st_write(canton_trend, "output/03_climate_change_analysis/shapefiles/trend_canton_04_23.shp", delete_layer = TRUE)

#visualize the trend (i.e. the slope of the linear regression)
plot_trend_by_location(commune_trend_clean, 
                       years_range = years_range, 
                       type = "slope",
                       location_type = "commune",
                       output_path = paste0(output_dir, "figures/trend/", "R0_trends_04_23_Commune.png"))

plot_trend_by_location(canton_trend, 
                       years_range = years_range, 
                       type = "slope",
                       location_type = "canton",
                       output_path = paste0(output_dir, "figures/trend/", "R0_trends_04_23_Canton.png"))
