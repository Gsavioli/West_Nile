# ------------------------------------------------------------------------------
# Script:     R0_Elevation_Script.R
# Author:     Reda Zahri
# Date:       July 2025
# Description:
#   - Compute and analyze the link between the R0 increase over the 2004-2023 period and the elevation
# ------------------------------------------------------------------------------

#set working directory to project folder
setwd("~/Uni/Master/Fourth Semester/Master Thesis/GitHub/West_Nile")

#source external functions for loading data, computing R0, summarizing and plotting
source("scripts/00_utils/04_R0_Elevation_Function.R")

#setting output directory to save results
output_dir <- "output/04_elevation_analysis/"


### 3) Comparing the increase of R0 vs the elevation ####

# --- current period inputs (2004-2023) ---
#creating the dataframe having R0 diff values and the elevation
elevation_raster_path <- "data/processed/elevation/elevation_2km.tif"
diff_raster_path <- "output/03_climate_change_analysis/rasters/diff_raster_04_23.tif"

#creating dataframe of elevation value and R0 diff value for each pixel within Switzerland
R0_diff_vs_elevation_04_23 <- R0_diff_vs_elevation(diff_raster_path, elevation_raster_path)

#plotting the plot of R0 diff vs elevation and saving
plot_R0_altitude(R0_diff_vs_elevation_04_23, 
                 title = "Avg number of days per year where R0 ≥ 1 difference (2023-2014) - (2013-2004) \nvs Altitude (m)",
                 output_path = paste0(output_dir, "plots/R0_diff_vs_elevation_04_23.png"))


# --- future period inputs (2030-2039 RCP scenarios) ---
rcp_scenarios <- c("RCP26", "RCP45", "RCP85")

#create lists to stacks the results
diff_raster_rcp_path <- list()
R0_diff_vs_elevation_rcp <- list()

#applying a for loop for each rcp scenario
for (rcp in rcp_scenarios) {
  #having the path for the diff rcp raster
  diff_raster_rcp_path[[rcp]] <- paste0("output/03_climate_change_analysis/rasters/diff_raster_", rcp, ".tif")
  
  #creating dataframe of elevation value and R0 diff value for each pixel within Switzerland
  R0_diff_vs_elevation_rcp[[rcp]] <- R0_diff_vs_elevation(diff_raster_path = diff_raster_rcp_path[[rcp]],
                                                          elevation_raster_path = elevation_raster_path)
  
  #plotting
  plot_R0_altitude(R0_diff_vs_elevation_rcp[[rcp]], 
                   title = paste0("Avg number of days per year where R0 ≥ 1 difference (2039-2030) - (2023-2014) \nvs Altitude (m) for the ", rcp, " scenario"),
                   output_path = paste0(output_dir, "plots/R0_diff_vs_elevation_", rcp, ".png"))
}

