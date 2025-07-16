#Information----

#Title: "Script-R0 comparing effect of climate change"
#Author: Reda Zahri, Giulia Savioli & Lilian Goepp
#Date: April 2025

##Goals----
# To create a risk map of cantons for West Nile Virus, based on R0, and table
#summary (as csv) with these risk values per commune/gemeinde. Also to create
#an animation of the the risk evolution per month.

##Data Sources----
#equations for R0 and temperature dependent variable from Di Pol et al. 2022

#rm(list = ls())
#gc()

#Install packages----
#install.packages("terra")
#install.packages("ggplot2")
#install.packages("future")
#install.packages("lubridate")
#install.packages("sf")
#install.packages("magick")
#install.packages("exactextractor")
#install.packages("dplyr")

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

#setting the working directory with all necessary files to import
#setwd("~/Uni/Master/Fourth Semester/Master Thesis/Code/Data")

### Plotting R0 diff vs Elevation
R0_diff_vs_elevation <- function(diff_raster, elevation_raster_path, output_path = NULL) {
  # Importing brute altitude
  elevation_200m <- rast(elevation_raster_path)
  crs(elevation_200m) <- "EPSG:21781"
  
  # Reprojection and alignment (grid of 2X2km)
  elevation_proj <- project(elevation_200m, diff_raster)
  elevation_2km_aligned <- resample(elevation_proj, diff_raster, method = "bilinear")
  elevation_2km_masked <- mask(elevation_2km_aligned, diff_raster[[1]])
  
  # Extracting values of raster
  diff_R0_values <- values(diff_raster)
  elevation_values <- values(elevation_2km_masked)
  
  # Filtering values to discard the NAs
  valid_indices <- !is.na(diff_R0_values) & !is.na(elevation_values)
  valid_diff_R0_values <- diff_R0_values[valid_indices]
  valid_elevation_values <- elevation_values[valid_indices]
  
  # Many values have R0 == 0, so we discard it for targetting only increasing R0
  #valid_elevation_values <- valid_elevation_values[valid_diff_R0_values != 0]
  #valid_diff_R0_values <- valid_diff_R0_values[valid_diff_R0_values != 0]
  
  # Creating datframe before plotting
  dataframe_R0_elevation <- data.frame(
    diff_R0_values = valid_diff_R0_values,
    elevation_values = valid_elevation_values
  )
  
  return(list(diff_R0_raster = diff_raster, elevation_raster = elevation_2km_masked, dataframe = dataframe_R0_elevation))
}

# Construire le plot
plot_R0_altitude <- function(dataframe, title=NULL, output_path = NULL) {
  #the dataframe must have two columns : one for the R0 diff between 2 bins, and one for the elevation of points
  p <- ggplot(dataframe, aes(x = elevation_values, y = diff_R0_values)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "loess", span = 0.5, se = TRUE, color = "darkred", linewidth = 1.2) +
  labs(
    title = title,
    x = "Elevation (m)",
    y = "R0 difference"
  ) +
  theme_minimal()

  # Sauvegarde ou affichage local
  if (!is.null(output_path)) {
    png(output_path, width = 1200, height = 1200, res = 300)
    print(p)
    dev.off()
  } else {
    print(p)
  }
}


### trying function
#R0_diff_vs_elevation_results<-R0_diff_vs_elevation(
#  diff_raster = diff_sum_R0_2_bins,
#  elevation_raster_path = "raw/elevation/DHM200.asc"
#)
#print(head(R0_diff_vs_elevation_results))
