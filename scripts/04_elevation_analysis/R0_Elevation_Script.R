#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Script:     R0_Elevation_Script.R
# Author:     Reda Zahri
# Date:       July 2025
# Description:
#   - Compute and analyze the link between the R0 increase over the 2004-2023 period and the elevation
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# 0) Initialisation----
library(terra)
library(ggplot2)
library(exactextractr)
library(dplyr)
library(rasterVis)
library(RColorBrewer)
library(sf)

#set working directory to project folder
setwd("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

#source external functions for loading data, computing R0, summarizing and plotting
source("scripts/00_utils/04_R0_Elevation_Function.R")

#setting output directory to save results
output_dir <- "output/04_elevation_analysis/"


# 1) Comparing R0 difference to elevation ####

### a) current period inputs (2004-2023)----
#creating the dataframe having R0 diff values and the elevation
elevation_raster_path <- "data/processed/elevation/elevation_2km.tif"
diff_raster_path <- "output/03_climate_change_analysis/rasters/diff_raster_04_23.tif"

#creating dataframe of elevation value and R0 diff value for each pixel within Switzerland
R0_diff_vs_elevation_04_23 <- R0_diff_vs_elevation(diff_raster_path, elevation_raster_path)


#plotting the plot of R0 diff vs elevation and saving
plot_R0_altitude(R0_diff_vs_elevation_04_23,
                 output_path = paste0(output_dir, "plots/R0_diff_vs_elevation_04_23.png"))

#plot the heatmap heatmap of this information and save

plot_R0_altitude_heatmap(R0_diff_vs_elevation_04_23,
                         x_min = 0, x_max = 2200, x_width = 25,
                         y_min = -15, y_max = 45, y_width = 1,
                         x_tick_divisions=10,
                         y_tick_divisions=12,
                         # title = ""
                         output_path = paste0(output_dir,"plots/R0_diff_vs_elevation_04_23_heatmap.png")
                         )


### b) future period inputs (2030-2039 RCP scenarios)----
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
  
  #plot the simple plot
  plot_R0_altitude(R0_diff_vs_elevation_rcp[[rcp]], 
                   output_path = paste0(output_dir, "plots/R0_diff_vs_elevation_", rcp, ".png"))
  
  #plot the heatmap heatmap of this information and save
  
  plot_R0_altitude_heatmap(R0_diff_vs_elevation_rcp[[rcp]], 
                           x_min = 0, x_max = 2500, x_width = 50,
                           y_min = -100, y_max = 150, y_width = 3.5,
                           x_tick_divisions = 5,
                           y_tick_divisions = 10,
                           # title = "",
                           output_path = paste0(output_dir, "plots/R0_diff_vs_elevation_heatmap_", rcp, ".png")
                           )
}


#2) Elevation threshold----
#above which elevation is the risk always negligible?

#first, need to get a raster with summarised R0 values per pixel, this is what
#was done in the R0_Summary script (see file 02_R0_analysis)

#retrieve the data providing a summary of R0 per pixel in Switzerland (copied from R_Summary_Script):

#source external functions for loading data, computing R0, summarizing and plotting
source("scripts/00_utils/02_R0_Summary_Function.R")

##a) current scenario----
R0_raster_04_23 <- rast("output/02_R0_analysis/rasters/R0_per_day_04_23.tif")
  
#summarize in a list with $result, $sum, $avg on current period
##reminder - summarise_R0 function will binarise the R0 values, sum them across
#all layers ($sum) and then provide an average per year ($avg) for each pixel
R0_summary_04_23 <- summarise_R0(R0_raster_04_23)

# Load elevation data
elevation_raster <- rast("data/processed/elevation/elevation_2km.tif")

# Extract pixel values from R0 raster
avg_vals <- values(R0_summary_04_23$avg)

# Extract elevation values
elev_vals <- values(elevation_raster)

# Combine into one data frame
df <- data.frame(elevation = elev_vals, avg_value = avg_vals)

# Remove NAs
df <- na.omit(df)

# Plot average raster values vs elevation
ggplot(df, aes(x = DHM200, y = sum)) +
  geom_point(alpha = 0.3, size = 0.5) +
  geom_smooth(method = "loess") +
  labs(x = "Elevation (m)", y = "Average Value") +
  theme_minimal()

# Find the maximum elevation at which risk is non-zero:
# Filter rows where avg_value is greater than zero
nonzero_rows <- df[df$sum > 0, ]

# Find the maximum elevation among these pixels
max_elev_nonzero <- max(nonzero_rows$DHM200, na.rm = TRUE)

max_elev_nonzero

##b) future scenario RCP 8.5----
#Repeat the process for RCP 8.5 (the'worst case' future scenario)
R0_raster_RCP8.5 <- rast("output/02_R0_analysis/rasters/R0_per_day_RCP85.tif")
R0_summary_RCP8.5 <- summarise_R0(R0_raster_RCP8.5)

# Extract pixel values from average raster
avg_vals <- values(R0_summary_RCP8.5$sum)

# Combine into one data frame
df <- data.frame(elevation = elev_vals, avg_value = avg_vals)

# Remove NAs
df <- na.omit(df)

# Plot average raster values vs elevation
ggplot(df, aes(x = DHM200, y = sum)) +
  geom_point(alpha = 0.3, size = 0.5) +
  labs(x = "Elevation (m)", y = "Average Value") +
  theme_minimal()

# Find the maximum elevation at which risk is non-zero:
#Filter rows where avg_value is greater than zero
nonzero_rows <- df[df$sum > 0, ]

# Find the maximum elevation among these pixels
max_elev_nonzero <- max(nonzero_rows$DHM200, na.rm = TRUE)

max_elev_nonzero

##c) future scenario RCP 2.6----
#Repeat the process for RCP 2.6 (the'best case' future scenario
R0_raster_RCP2.6 <- rast("output/02_R0_analysis/rasters/R0_per_day_RCP26.tif")
R0_summary_RCP2.6 <- summarise_R0(R0_raster_RCP2.6)

# Extract pixel values from average raster
avg_vals <- values(R0_summary_RCP2.6$sum)

# Combine into one data frame
df <- data.frame(elevation = elev_vals, avg_value = avg_vals)

# Remove NAs
df <- na.omit(df)

# Plot average raster values vs elevation
ggplot(df, aes(x = DHM200, y = sum)) +
  geom_point(alpha = 0.3, size = 0.5) +
  labs(x = "Elevation (m)", y = "Average Value") +
  theme_minimal()

# Find the maximum elevation at which risk is non-zero:
#Filter rows where avg_value is greater than zero
nonzero_rows <- df[df$sum > 0, ]

# Find the maximum elevation among these pixels
max_elev_nonzero <- max(nonzero_rows$DHM200, na.rm = TRUE)

max_elev_nonzero

