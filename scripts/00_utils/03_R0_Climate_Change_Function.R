# ------------------------------------------------------------------------------
# Script:     R0 and Climate Change Trend Analysis Functions
# Authors:    Reda Zahri
# Date:       May 2025
# Description:
#   - Split the 2004-2023 period in two 10-years intervals (2004-2013 and 2014-2023) and check for trends in R0 per pixel, commune and canton
#   - Analyzing trend of R0 per pixel per year
#   - Compare last 10-years interval (2014-2023) with future temperature RCP scenario (2030-2039)
# ------------------------------------------------------------------------------


# Splitting the 2004-2023 period into two 10-years intervals
split_in_equal_bins <- function(raster, dates) {
  # Here we split the period in two intervals
  # Extracting the length of the period and the number of interval to create (n_bins)
  years <- format(dates, "%Y")
  unique_years <- unique(as.integer(years))
  total_years <- length(unique_years)
  n_bins <- 2
  bin_years <- total_years / n_bins
  bins <- list()
  
  #creating pre-indexing for each 10-year interval
  for (i in 1:n_bins) {
    start_year <- unique_years[1] + (i - 1) * bin_years
    end_year <- start_year + bin_years - 1
    bins[[paste0("bin", i)]] <- which(as.integer(years) >= start_year & as.integer(years) <= end_year)
  }
  
  #extracting indices
  last_bin_indices <- bins[[paste0("bin", n_bins)]]
  second_last_bin_indices <- bins[[paste0("bin", n_bins - 1)]]
  
  #extracting raster with indices
  raster_last_bin <-raster[[last_bin_indices]]
  raster_second_last_bin <-raster[[second_last_bin_indices]]
  
  #dates associated to respective interval
  last_bin_dates <- dates[last_bin_indices]
  second_last_bin_dates <- dates[second_last_bin_indices]
  
  return(list(
    raster_last_bin = raster_last_bin, 
    dates_last_bin = last_bin_dates,
    raster_second_last_bin = raster_second_last_bin,
    dates_second_last_bin = second_last_bin_dates))
}

#binarize for each period and/or interval and compute the sum of days for which R0 >= 1 per pixel
binary_sum_raster <- function(raster_subset) {
  binary_raster <- raster_subset >= 1
  sum(binary_raster, na.rm = TRUE)
}

#computing the difference in the average of number of days for which R0 >= 1 between two specific period intervals
diff_sum_r0_last_bins <- function(raster_last_bin, raster_second_last_bin, dates_of_last_bin, dates_of_second_last_bin) {
  
  # Computing the function
  sum_last <- binary_sum_raster(raster_last_bin)
  sum_second_last <- binary_sum_raster(raster_second_last_bin)
  
  # Normalize by the number of years in each bin --> averaging by 10 years here
  nb_years_last <- as.numeric(difftime(max(dates_of_last_bin), min(dates_of_last_bin), units = "days")) / 365
  nb_years_second <- as.numeric(difftime(max(dates_of_second_last_bin), min(dates_of_second_last_bin), units = "days")) / 365
  
  # Mean per year
  avg_last <- sum_last / nb_years_last
  avg_second <- sum_second_last / nb_years_second
  
  # Normalized difference
  diff_normalized <- avg_last - avg_second
  
  return(diff_normalized)
}

### PLOTTING DIFF R0 ####
<<<<<<< Updated upstream
plot_diff_raster <- function(diff_raster, output_path = NULL, title = NULL) {
  min_val <- min(values(diff_raster), na.rm = TRUE)
  max_val <- max(values(diff_raster), na.rm = TRUE)
  abs_max <- max(abs(min_val), abs(max_val))
  
  plt <- levelplot(
=======
plot_diff_raster <- function(diff_raster, output_path = NULL, title = "") {
  # Tricolour pallette : blue -> grey -> red
  color_palette <- colorRampPalette(c("blue", "grey", "red"))(100)
  
  # Fixed scale from -150 to 150
  breaks <- seq(-150, 150, length.out = 101)
  
  plt <- rasterVis::levelplot(
>>>>>>> Stashed changes
    diff_raster,
    margin = FALSE,
    col.regions = colorRampPalette(c("blue", "grey", "red"))(100),
    at = seq(-abs_max, abs_max, length.out = 101),
    main = title
  )
  
  if (!is.null(output_path)) {
    png(output_path, width = 1200, height = 1000)
    print(plt)
    dev.off()
  } else {
<<<<<<< Updated upstream
<<<<<<< Updated upstream
<<<<<<< Updated upstream
<<<<<<< Updated upstream
    print(plt) #plot it locally if any output is specified
=======
    print(plt)  # Will display locally if no output_path
>>>>>>> Stashed changes
=======
    print(plt)  # Will display locally if no output_path
>>>>>>> Stashed changes
=======
    print(plt)  # Will display locally if no output_path
>>>>>>> Stashed changes
=======
    print(plt)  # Will display locally if no output_path
>>>>>>> Stashed changes
  }
}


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
    scale_fill_gradient2(low = "blue", mid = "grey", high = "red", midpoint = 0) +
    labs(title = title,
         fill = "Difference") +
    theme_minimal()
  
  if (!is.null(output_path)) {
    png(output_path, width = 1200, height = 1000)
    print(plt)
    dev.off()
  } else {
    print(plt) #plot it locally if any output is specified
  }
}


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
plot_trend_raster <- function(raster_obj, title, output_path = NULL) {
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
    png(output_path, width = 1200, height = 1000)
    print(plt)
    dev.off()
  } else {
    print(plt)
  }
}


## Analyzing trend per canton/commune ##
#computing the R0 trend per municipality
R0_trend_by_location <- function(location_path, trend_result) {
  # load the corresponding SHP file (communes or cantons) and reproject accordingly
  locations <- st_read(location_path) %>%
    st_make_valid() %>%
    st_transform(crs = "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0")
  
  locations_vect <- vect(locations)
  
  # extract the layer slope/pval
  slope_raster <- trend_result$slope
  pval_raster <- trend_result$pval
  
  # extract the mean slope/pval for each entity of the SHP
  slope_by_location <- extract(slope_raster, locations_vect, fun = mean, na.rm = TRUE)
  pval_by_location <- extract(pval_raster, locations_vect, fun = mean, na.rm = TRUE)
  
  # merge the data with the SHP file to have values in each entity
  trend_stats <- locations %>%
    dplyr::mutate(
      R0_slope = slope_by_location[, 2],  # la 2e colonne contient les moyennes
      R0_pval = pval_by_location[, 2]
    )
  
  return(trend_stats)
}

#plotting the R0 trend analysis per municipality
plot_trend_by_location <- function(trend_stats, years_range, 
                                      type = c("slope", "pval"), 
                                      output_path = NULL,
                                      location_type) {
  type <- match.arg(type)
  
  if (type == "slope") {
    plot_title <- paste0("Trend in R0 (slope) per ", location_type, " years ", years_range)
    fill_var <- "R0_slope"
    fill_label <- "Slope"
    
    # defining a scale where grey is centered at 0
    max_abs <- max(abs(trend_stats[[fill_var]]), na.rm = TRUE)
    color_limits <- c(-max_abs, max_abs)
    
    my_palette <- scale_fill_gradient2(
      low = "blue",
      mid = "grey",
      high = "red",
      midpoint = 0,
      limits = color_limits,
      name = fill_label
    )
    
    p <- ggplot(trend_stats) +
      geom_sf(aes_string(fill = fill_var)) +
      my_palette +
      labs(title = plot_title) +
      theme_minimal()
    
  } else {  # type == "pval"
    plot_title <- paste0("P-value of R0 trend per ", location_type, " years ", years_range)
    fill_var <- "R0_pval"
    fill_label <- "P-value"
    
    p <- ggplot(trend_stats) +
      geom_sf(aes_string(fill = fill_var)) +
      scale_fill_viridis_c(option = "plasma", direction = -1, name = fill_label) +
      labs(title = plot_title) +
      theme_minimal()
  }
  
  if (!is.null(output_path)) {
    png(output_path, width = 1200, height = 1000)
    print(p)
    dev.off()
    message("Plot saved to: ", output_path)
  } else {
    print(p)
  }
}

