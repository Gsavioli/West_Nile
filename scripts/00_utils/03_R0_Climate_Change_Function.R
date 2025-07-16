# ------------------------------------------------------------------------------
# Script:     R0 comparing effect of climate change
# Authors:    Reda Zahri, Giulia Savioli, Lilian Goepp
# Date:       May 2025
# Description:
#   - Computes the basic reproduction number (R0) for WNV at pixel level
#   - Aggregates results to summary risk maps by geographic location (commune/canton)
#   - Designed for reproducible analysis using modular functions
# ------------------------------------------------------------------------------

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

###trying to do it with only functions###
### SPLITTING THE YEARS INTO BINS ####
split_in_equal_bins <- function(raster, dates) {
  # Ask the user how many bins he/she wants to have
  # To make comparison of the R0 increase over time
  years <- format(dates, "%Y")
  unique_years <- unique(as.integer(years))
  total_years <- length(unique_years)
  
  # Asking User
  repeat {
    cat("The total period covers: ", total_years, "years (", unique_years[1], "to", tail(unique_years, 1), ")\n")
    n_bins <- as.integer(readline(prompt = "How many equally distants bins would you like to have ? "))
    
    if (!is.na(n_bins) && total_years %% n_bins == 0) {
      break
    } else {
      cat("Invalid number of bins. The period must be equally divided (e.g for a period of 2010-2013 (14 years): 2, 7, 14).\n")
    }
  }
  
  bin_years <- total_years / n_bins
  bins <- list()
  
  for (i in 1:n_bins) {
    start_year <- unique_years[1] + (i - 1) * bin_years
    end_year <- start_year + bin_years - 1
    bins[[paste0("bin", i)]] <- which(as.integer(years) >= start_year & as.integer(years) <= end_year)
  }
  
  #extracting indexes
  last_bin_indices <- bins[[paste0("bin", n_bins)]]
  second_last_bin_indices <- bins[[paste0("bin", n_bins - 1)]]
  
  #extracting raster
  raster_last_bin <-raster[[last_bin_indices]]
  raster_second_last_bin <-raster[[second_last_bin_indices]]
  
  # Dates associated to respective bins
  last_bin_dates <- dates[last_bin_indices]
  second_last_bin_dates <- dates[second_last_bin_indices]
  
  return(list(
    raster_last_bin = raster_last_bin, 
    dates_last_bin = last_bin_dates,
    raster_second_last_bin = raster_second_last_bin,
    dates_second_last_bin = second_last_bin_dates))
}

binary_sum_raster <- function(raster_subset) {
  binary_raster <- raster_subset >= 1
  sum(binary_raster, na.rm = TRUE)
}

diff_sum_r0_last_bins <- function(raster_last_bin, raster_second_last_bin, dates_of_last_bin, dates_of_second_last_bin) {
  
  sum_last <- binary_sum_raster(raster_last_bin)
  sum_second_last <- binary_sum_raster(raster_second_last_bin)
  
  # Normalize by the number of year in each bin
  nb_years_last <- as.numeric(difftime(max(dates_of_last_bin), min(dates_of_last_bin), units = "days")) / 365
  nb_years_second <- as.numeric(difftime(max(dates_of_second_last_bin), min(dates_of_second_last_bin), units = "days")) / 365
  
  # Mean per year
  avg_last <- sum_last / nb_years_last
  avg_second <- sum_second_last / nb_years_second
  
  # Normalize diff
  diff_normalized <- avg_last - avg_second
  
  return(diff_normalized)
}


#trying splitting function
#dates <- seq(as.Date("2010-01-01"), as.Date("2023-12-31"), by = "day")
#R0_per_day_10_23 <- rast("Outputs/Rasters/R0_result_2010_2023.nc")

#diff_raster_try <- diff_sum_r0_last_bins(R0_per_day_10_23, dates)

### Try to do it per location : either canton or commune
diff_sum_by_location <- function(location_path, diff_raster){
  # import the SHP file
  locations <- st_read(location_path) %>%
    st_make_valid() %>%
    st_transform(crs = "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
  locations_vect <- vect(locations)
  
  #extract per polygon
  diff_by_loc <- extract(diff_raster, locations_vect, fun = mean, na.rm = TRUE)
  
  #add the result to the SHP dataframe
  result <- locations %>%
    mutate(R0_diff = diff_by_loc[, 2])
  
  return(result)
}

#function for plotting
#create a function to plot R0-diff for each location
plot_diff_raster_by_location <- function(diff_location, output_path = NULL, title = NULL){
  plt <- ggplot(diff_location) +
    geom_sf(aes(fill = R0_diff)) +
    scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
    labs(title = title,
         subtitle = "Comparison between the two last periods",
         fill = "Difference") +
    theme_minimal()
  
  if (!is.null(output_path)) {
    png(output_path, width = 2000, height = 1800, res = 300)
    print(plt)
    dev.off()
  } else {
    print(plt) #plot it locally if any output is specified
  }
}
  
  


### PLOTTING DIFF R0 ####
plot_diff_raster <- function(diff_raster, output_path = NULL, title = NULL) {
  min_val <- min(values(diff_raster), na.rm = TRUE)
  max_val <- max(values(diff_raster), na.rm = TRUE)
  abs_max <- max(abs(min_val), abs(max_val))
  
  plt <- levelplot(
    diff_raster,
    margin = FALSE,
    col.regions = colorRampPalette(c("blue", "grey", "red"))(100),
    at = seq(-abs_max, abs_max, length.out = 101),
    main = title
  )
  
  if (!is.null(output_path)) {
    png(output_path, width = 2000, height = 1800, res = 300)
    print(plt)
    dev.off()
  } else {
    print(plt) #plot it locally if any output is specified
  }
}
#try to visualize the plot (if any output is given, it will just plot it on Rstudio)
#plot_diff_raster(diff_raster_try, title = "Difference of R0 ≥ 1 sum per bin (2023-2017) vs (2017-2010)")



### ANALYZE PER YEAR ####
### First we stack the sum of R0 per year
sum_r0_per_year <- function(raster_stack, dates) {
  years <- as.integer(format(dates, "%Y"))
  layer_dates <- data.frame(
    layer_index = 1:nlyr(raster_stack),
    year = years
  )
  
  R0_per_year_list <- list()
  
  for (yr in unique(layer_dates$year)) {
    indices <- layer_dates$layer_index[layer_dates$year == yr]
    R0_year <- raster_stack[[indices]]
    R0_year_binary <- R0_year >= 1
    R0_year_sum <- sum(R0_year_binary, na.rm = TRUE)
    names(R0_year_sum) <- paste0("R0days_", yr)
    R0_per_year_list[[as.character(yr)]] <- R0_year_sum
  }
  
  rast(R0_per_year_list)
}


#trying to raster stack per year function
#R0_per_day_10_23 <- rast("Outputs/Rasters/R0_result_2010_2023.nc")
#dates <- seq(as.Date("2010-01-01"), as.Date("2023-12-31"), by = "day")
#R0_per_year_try <- sum_r0_per_year(R0_per_day_10_23, dates)


### ANALYZE LINEAR TREND PER YEAR
calculate_trend_stats <- function(r0_per_year_stack) {
  #extract the first and last year of the R0_per_year_stack object
  layer_names <- names(r0_per_year_stack)
  start_year <- as.integer(layer_names[1])
  end_year <- as.integer(layer_names[length(layer_names)])
  years_vector <- start_year:end_year
  
  # Apply linear regression
  trend_stats <- app(r0_per_year_stack, fun = function(x) {
    if (all(is.na(x))) return(c(NA, NA))
    model <- lm(x ~ years_vector)
    coef <- summary(model)$coefficients
    slope <- coef[2, 1]
    pval <- coef[2, 4]
    c(slope, pval)
  })
  
  names(trend_stats) <- c("slope", "pval")
  return(list(result = trend_stats, slope = trend_stats[[1]], pval = trend_stats[[2]]))
}

# Plotting locally or saving it if output path is mentionned
plot_raster <- function(raster_obj, title, output_path = NULL) {
  # define symmetric color scale around 0
  max_abs_slope <- max(abs(terra::values(raster_obj)), na.rm = T)
  
  # custom the palette (negative = blue, positive = red, 0 = grey)
  my_palette <- colorRampPalette(c("blue","grey","red"))(100)
  plt <- levelplot(
    raster_obj,
    margin = FALSE,
    col.regions = my_palette,
    at = seq(-max_abs_slope, max_abs_slope, length.out = 101),
    colorkey = list(
      space = "right",
      labels = list(at = c(-max_abs_slope, 0, max_abs_slope), labels = c(paste0("-", round(max_abs_slope, 2)), "0", paste0("+", round(max_abs_slope, 2))))
    ),
    main = title
  )
  
  if (!is.null(output_path)) {
    png(output_path, width = 1200, height = 1000, res = 300)
    print(plt)
    dev.off()
  } else {
    print(plt)
  }
}

### try
#trend_stats_try <- calculate_trend_stats(R0_per_year_try)
#plotting only the slope of linear regression
#plot_raster(trend_stats_try$slope,
#            title = "Trend of number of R0 ≥ 1 per year (2010-2023)")
#plotting the slope for pval < 0.05 
#trend_signif_try <- mask(trend_stats_try$slope, trend_stats_try$pval < 0.05, maskvalue = NA)
#plot_raster(trend_signif_try,
#            title = "Signif trend of number of R0 ≥ 1 per year (2010-2023)")

