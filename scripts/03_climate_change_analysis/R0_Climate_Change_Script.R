# ------------------------------------------------------------------------------
# Script:     R0_Climate_Change_Script.R
# Author:     Reda Zahri
# Date:       July 2025
# Description:
#   - Compute and analyze the trends of R0 over period of 2004-2023 and over future climate change RCP scenarios
#   - Uses modular functions from 00_utils/03_R0_Climate_Change_Function.R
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
library(rasterVis)
library(RColorBrewer)

#set working directory to project folder
setwd("~/Uni/Master/Fourth Semester/Master Thesis/GitHub/West_Nile")

#source external functions for loading data, computing R0, summarizing and plotting
source("scripts/00_utils/03_R0_Climate_Change_Function.R")

#setting output directory to save results
output_dir <- "output/03_climate_change_analysis/"


### 1) Analyzing impact of climate change for 10-years period intervals ####

# --- current period inputs (2004-2023) ---
# settings initial values
start_date <- "2004-01-01"
end_date <- "2023-12-31"
years_range <- "2004-2023"
dates <- seq(as.Date(start_date), as.Date(end_date), by = "day")
R0_per_day_04_23 <- rast("output/02_R0_analysis/rasters/R0_per_day_04_23.tif")

#creating equally distant bins and make the difference of the two last bins created
R0_bins_04_23 <- split_in_equal_bins(R0_per_day_04_23, dates)
diff_raster_04_23 <- diff_sum_r0_last_bins(raster_last_bin = R0_bins_04_23$raster_last_bin,
                                           raster_second_last_bin = R0_bins_04_23$raster_second_last_bin,
                                           dates_of_last_bin = R0_bins_04_23$dates_last_bin, 
                                           dates_of_second_last_bin = R0_bins_04_23$dates_second_last_bin ) #here 2 bins (2004-2013) - (2014-2023)
# plotting the results, 
plot_diff_raster(diff_raster_04_23, 
                 title = "Diff of avg number of days for which R0 ≥ 1 per year in each 10years interval : \n(2023-2014) vs (2013-2004)",
                 output_path = paste0(output_dir, "figures/", "R0_avg_diff_23_14_vs_13_04.png"))


###computing the diff result per cantons and communes
#setting path to swiss borders
cantons_path <- "data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp"
communes_path <- "data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.shp"

#computing
diff_canton <- diff_sum_by_location(cantons_path, diff_raster_04_23)
diff_communes <- diff_sum_by_location(communes_path, diff_raster_04_23)

#plotting and saving
plot_diff_raster_by_location(diff_canton, 
                             title = "Comparing 2004-2013 vs 2014-2023 per canton",
                             output_path = paste0(output_dir, "figures/", "R0_avg_diff_23_14_vs_13_04_Canton.png"))
plot_diff_raster_by_location(diff_communes, 
                             title = "Comparing 2004-2013 vs 2014-2023 per commune",
                             output_path = paste0(output_dir, "figures/", "R0_avg_diff_23_14_vs_13_04_Commune.png"))



# --- future period inputs (2030-2039 RCP scenarios) ---
# comparing the RCP scenarios (2039-2030) with the last 10-years interval (2023-2014)
#setting inital values
start_date_rcp <- "2030-01-01"
end_date_rcp <- "2039-12-31"
years_range_rcp <- "2030-2039"
dates_rcp <- seq(as.Date(start_date_rcp), as.Date(end_date_rcp), by = "day")
rcp_scenarios <- c("RCP26", "RCP45", "RCP85")

#create lists to stacks the results
R0_per_day_rcp <- list()
diff_raster_rcp <- list()

for (rcp in rcp_scenarios) {
  #Load the raster respectively to the RCP scenario
  R0_per_day_rcp[[rcp]] <- rast(paste0("output/02_R0_analysis/rasters/R0_per_day_", rcp, ".tif"))
  
  #Calculate the diff between RCP period and the last 10-years interval
  diff_raster_rcp[[rcp]] <- diff_sum_r0_last_bins(raster_last_bin = R0_per_day_rcp[[rcp]],
                                                  raster_second_last_bin = R0_bins_04_23$raster_last_bin,
                                                  dates_of_last_bin = dates_rcp,
                                                  dates_of_second_last_bin = R0_bins_04_23$dates_last_bin)
  
  #Save the figure
  plot_diff_raster(diff_raster_rcp[[rcp]],
                   title = paste0("Diff of avg number of days for which R0 ≥ 1 per year in each bin : \n", rcp, " (2039-2030) vs (2023-2014)"),
                   output_path = paste0(output_dir, "figures/", "R0_avg_diff_39_30_vs_23_14_", rcp, ".png"))
}




### 2) Analyzing yearly trend of R0 doing a linear regression ####
# --- current period inputs (2004-2023) ---
# first, stacking the sum of R0 per year
R0_per_year_04_23 <- sum_r0_per_year(R0_per_day_04_23, dates)
# Doing the linear regression
trend_stats_04_23 <- calculate_trend_stats(R0_per_year_04_23)
# plotting only the slope of linear regression
plot_raster(trend_stats_04_23$slope,
            title = "Trend of number of day for which R0 ≥ 1 per year (2023-2004)",
            output_path = paste0(output_dir, "figures/", "R0_trends_04_23.png"))




# --- future period inputs (2030-2039 RCP scenarios) ---
# Create list for stacking results
R0_per_year_rcp <- list()
trend_stats_rcp <- list()

#but not enough good outputs too short period of time with too low variation
for (rcp in rcp_scenarios) {
  #stacking the sum of R0 per year for each RCP
  R0_per_year_rcp[[rcp]] <- sum_r0_per_year(R0_per_day_rcp[[rcp]], dates_rcp)
  
  #doing the linear regression for each RCP
  trend_stats_rcp[[rcp]] <- calculate_trend_stats(R0_per_year_rcp[[rcp]])
  
  # plotting only the slope of linear regression
  plot_raster(trend_stats_rcp[[rcp]]$slope, title = paste0("Trend for ", rcp))
}
