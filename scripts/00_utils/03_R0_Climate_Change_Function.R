# ------------------------------------------------------------------------------
# Script:     R0 and Climate Change Trend Analysis Functions
# Authors:    Reda Zahri, upadated Giulia Savioli
# Date:       May 2025, December 2025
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
  
  #creating pre-indexing for each 10-years interval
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

#binnarize for each period and/or interval and computing the sum of days for which R0 >= 1 per pixel
binary_sum_raster <- function(raster_subset) {
  binary_raster <- raster_subset >= 1
  sum(binary_raster, na.rm = TRUE)
}

#computing the difference in the average of number of days for which R0 >= 1 between two specific period intervals
diff_sum_r0_last_bins <- function(raster_last_bin, raster_second_last_bin, dates_of_last_bin, dates_of_second_last_bin) {
  
  # Computing the function
  sum_last <- binary_sum_raster(raster_last_bin)
  sum_second_last <- binary_sum_raster(raster_second_last_bin)
  
  # Normalize by the number of year in each bin --> averaging by 10 years here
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
plot_diff_raster <- function(diff_raster, output_path = NULL, title = "", legend_title) {
  # Set colour palette
  color_palette <- colorRampPalette(c("blue", "grey", "red"))(100)
  
  # Fixed colour scale with value range from -150 to 150
  breaks <- seq(-150, 150, length.out = 101)
  
  plt <- rasterVis::levelplot(
    diff_raster,
    margin = FALSE,
    col.regions = color_palette,
    at = breaks,
    main = list(label = title, cex = 2),
    xlab = list("Longitude", cex = 1.2),    
    ylab = list("Latitude", cex = 1.2),
    scales = list(cex = 1.2),
    
    colorkey = list(
      labels = list(cex = 1.2),
      width = 1.5,
      height = 1
    )
  )
  
  if (!is.null(output_path)) {
    png(output_path, width = 1720, height = 1000, res = 200)
    print(plt)
    grid::grid.text(legend_title, rot=90, y=unit(0.55, "npc"), x=unit(0.98, "npc"),
                    gp = grid::gpar(fontsize = 14))
        dev.off()
    message("Plot saved to: ", output_path)
  } else {
    print(plt)  # Display locally if no output_path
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
  diff_by_loc <- terra::extract(diff_raster, locations_vect, fun = mean, na.rm = TRUE)
  
  #add the result to the SHP dataframe
  result <- locations %>%
    mutate(R0_diff = diff_by_loc[, 2])
  
  return(result)
}

#function for plotting
#create a function to plot R0-diff for each location
plot_diff_raster_by_location <- function(diff_location, output_path = NULL, title = NULL) {
  plt <- ggplot(diff_location) +
    geom_sf(aes(fill = R0_diff)) +
    scale_fill_gradient2(
      low = "blue", mid = "grey", high = "red",
      midpoint = 0,
      limits = c(-60, 60),
      oob = scales::squish
    ) +
    labs(
      title = title,
      fill = "Difference"
    ) +
    theme_minimal()
  
  if (!is.null(output_path)) {
    png(output_path, width = 1200, height = 1000, res = 200)
    print(plt)
    dev.off()
    message("Plot saved to: ", output_path)
  } else {
    print(plt)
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
plot_trend_raster <- function(raster_obj, title = "", output_path = NULL) {
  # Define the palette centred around 0: blue (negative values), grey (0), red (positive values)
  my_palette <- colorRampPalette(c("blue", "grey", "red"))(100)
  
  # Define the breaks
  breaks <- seq(-4, 4, length.out = 101)
  
  # Create plot
  plt <- rasterVis::levelplot(
    raster_obj,
    margin = FALSE,
    col.regions = my_palette,
    at = breaks,
    xlab = list("Longitude", cex = 1.2),    
    ylab = list("Latitude", cex = 1.2),
    scales = list(cex = 1.2),
    colorkey = list(
      space = "right",
      labels = list(at = c(-4, 0, 4), labels = c("-4", "0", "4"), cex = 1.2),   
      width = 1.5,
      height = 1
    ),
    main = list(label = title, cex = 1.5)
  )
  
  # Save or display
  if (!is.null(output_path)) {
    png(output_path, width = 1720, height = 1000, res = 200)
    print(plt)
    grid::grid.text("Slope", y=unit(0.92, "npc"), x=unit(0.95, "npc"),
                    gp = grid::gpar(fontsize = 14))
    dev.off()
    message("Plot saved to: ", output_path)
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
                                   title = "", 
                                   type = c("slope", "pval"), 
                                   output_path = NULL,
                                   location_type) {
  type <- match.arg(type)
  
  if (type == "slope") {
    plot_title <- title
    fill_var <- "R0_slope"
    fill_label <- "Slope"
    
    # Palette symétrique centrée à 0
    color_limits <- c(-4, 4)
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
      labs(title = plot_title,
           fill = fill_label,
           x= "Longitude",
           y = "Latitude") +
      theme_minimal()+
      guides(
        fill = guide_colorbar(
          barwidth = 1.5,    # Make the width larger
          barheight = 20,   # Increase the height for better visibility
          # Box around the entire scale + external ticks
          frame.colour = "black",        # border around scale
          frame.linewidth = 0.5,
          ticks.colour = "black"        # tick mark color
        )
      ) +
      theme(
        legend.title = element_text(size = 14),
        legend.text = element_text(size = 12),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14),
        axis.title.y = element_text(hjust = 0.5, vjust = 2),
        panel.grid = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
        axis.ticks = element_line(colour = "black", linewidth = 0.5),
        axis.ticks.length = unit(0.2, "cm")
        
      )
    
  } else {  # type == "pval"
    plot_title <- title
    fill_var <- "R0_pval"
    fill_label <- "P-value"
    
    p <- ggplot(trend_stats) +
      geom_sf(aes_string(fill = fill_var)) +
      scale_fill_viridis_c(option = "plasma", direction = -1, name = fill_label) +
      labs(title = plot_title,
           fill = fill_label,
           x= "Longitude",
           y = "Latitude") +
      theme_minimal()+
      guides(
        fill = guide_colorbar(
          barwidth = 1.5,    # Make the width larger
          barheight = 20,   # Increase the height for better visibility
          # Box around the entire scale + external ticks
          frame.colour = "black",        # border around scale
          frame.linewidth = 0.5,
          ticks.colour = "black"        # tick mark color
        )
      ) +
      theme(
        legend.title = element_text(size = 14),
        legend.text = element_text(size = 12),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14),
        axis.title.y = element_text(hjust = 0.5, vjust = 2),
        panel.grid = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
        axis.ticks = element_line(colour = "black", linewidth = 0.5),
        axis.ticks.length = unit(0.2, "cm")
        
      )
      }
  
  # Export ou affichage
  if (!is.null(output_path)) {
    png(output_path, width = 1720, height = 1000, res = 200)
    print(p)
    dev.off()
    message("Plot saved to: ", output_path)
  } else {
    print(p)
  }
}

#DELETE ME LATER----
plot_summary_by_location_R0 <- function(R0_stats, years_range,
                                        plot_title = "",
                                        type = c("sum", "avg"), 
                                        threshold = 1, 
                                        output_path = NULL) {
  type <- match.arg(type)
  
  # Select the variable to represent
  fill_var <- if (type == "sum") "R0_sum" else "R0_avg"
  fill_label <- if (type == "sum") expression(Sum~of~Days~per~Year~with~R[0]~ ">= 1") else expression(Mean~Days~per~Year~with~R[0]~ ">= 1")
  
  p <- ggplot(R0_stats) +
    geom_sf(aes(fill = !!sym(fill_var))) +
    scale_fill_viridis_c(
      option = "viridis",  # or "magma", "plasma", etc.
      limits = c(0, 180),  
      breaks = seq(0,180, by = 20),
      na.value = "grey90"
    ) +
    labs(title = plot_title,
         fill = fill_label,
         x= "Longitude",
         y = "Latitude") +
    theme_minimal()+
    guides(
      fill = guide_colorbar(
        barwidth = 1.5,    # Make the width larger
        barheight = 20,   # Increase the height for better visibility
        title.position = "top",  # Move title to right of bar
        label.position = "top",   # Keep labels on right too
        # Box around the entire scale + external ticks
        frame.colour = "black",        # border around scale
        frame.linewidth = 0.5,
        ticks.colour = "black"        # tick mark color
      )
    )+
    theme(
      legend.position = "right",
      legend.title    = element_text(angle = 90,vjust = -0.5, hjust = 0.6, size = 14),
      legend.text = element_text(size = 12),
      axis.text = element_text(size = 12),
      axis.title = element_text(size = 14),
      axis.title.y = element_text(hjust = 0.5, vjust = 2),
      panel.grid = element_blank(),
      panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
      axis.ticks = element_line(colour = "black", linewidth = 0.5),
      axis.ticks.length = unit(0.2, "cm")
      
    )
  
  # Save or display
  if (!is.null(output_path)) {
    png(output_path, width = 1720, height = 1000, res = 200)
    print(p)
    dev.off()
    message("Plot saved to: ", output_path)
  } else {
    print(p)
  }
}
#END OF DELETE
