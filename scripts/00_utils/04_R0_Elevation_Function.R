# ------------------------------------------------------------------------------
# Script:     R0 Trend and links to Elevation Functions
# Authors:    Reda Zahri, updated by Giulia Savioli
# Date:       July 2025, December 2025
# Description:
#   - Create a dataframe for each pixel with its values : R0 diff and Elevation Value
#   - Plot a Graph of R0 diff vs the Elevation Value
# ------------------------------------------------------------------------------



### Plotting R0 diff vs Elevation
# Function to create a dataframe linking for each pixel, its R0 diff value and the Elevation value
R0_diff_vs_elevation <- function(diff_raster_path, elevation_raster_path, R0_per_day_path, output_path = NULL) {
  # Importing processed altitude
  elevation_2km <- rast(elevation_raster_path)
  diff_raster <- rast(diff_raster_path)
  R0_per_day <- rast(R0_per_day_path)
  
  # Extracting values of raster
  diff_R0_values <- values(diff_raster)
  elevation_values <- values(elevation_2km)
  
  R0_summary <- summarise_R0(R0_per_day)
  names(R0_summary$avg) <- "avg" #to avoid confusion, ensure the avg values are named avg.
  R0_summary_values <- values(R0_summary$avg)
  
  # Filtering values to discard the NAs
  valid_indices <- !is.na(diff_R0_values) & !is.na(elevation_values) & !is.na(R0_summary_values)
  valid_diff_R0_values <- diff_R0_values[valid_indices]
  valid_elevation_values <- elevation_values[valid_indices]
  valid_R0_summary_values <- R0_summary_values[valid_indices]
  
  # Creating dataframe before plotting
  dataframe_R0_elevation <- data.frame(
    diff_R0_values = valid_diff_R0_values,
    elevation_values = valid_elevation_values,
    R0_summary_values = valid_R0_summary_values
  )
  
  return(dataframe_R0_elevation)
}

# Create the simple plot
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
    coord_cartesian(xlim = c(0, 4000)) +
    theme_minimal(base_size = 16) +  # Increases test size
    theme(
      plot.title = element_text(size = 20, face = "bold", hjust = 0.5),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 14)
    )

  # Save or display locally
  if (!is.null(output_path)) {
    png(output_path, width = 1200, height = 1200, res = 200)
    print(p)
    dev.off()
    message("Plot saved to: ", output_path)
  } else {
    print(p)
  }
}

# Create the heat plot (bins)
plot_R0_altitude_heatmap <- function(dataframe,
                                     x_min, x_max, x_width,
                                     y_min, y_max, y_width,
                                     x_tick_divisions=5,
                                     y_tick_divisions=5,
                                     title=NULL,
                                     output_path=NULL) {
  #the dataframe must have two columns : one for the R0 diff between 2 bins, and one for the elevation of points
  
  # Bin your dataframe by elevation: put each value in a bin of a certain width (e.g. 50m)
  df_binned <- dataframe %>%
    mutate(elev_bin = cut(elevation_values, 
                          breaks = seq(x_min, x_max, by = x_width),
                          include.lowest = TRUE))
  
  #for each bin, calculate summary stats to be plotted as points on the heat map later (mean and SD)
  stats_df <- df_binned %>%
    group_by(elev_bin) %>%
    summarise(elev_mid = mean(elevation_values, na.rm = TRUE),
              mean_R0_diff = mean(diff_R0_values, na.rm = TRUE),
              sd_R0_diff = sd(diff_R0_values, na.rm = TRUE),
              sem_R0_diff = sd(diff_R0_values, na.rm = TRUE) / sqrt(n()),
              .groups = "drop")
  
  # Plot the heat map plus mean of R0 diff at each elevation bin
  p <- ggplot(dataframe, aes(x = elevation_values, y = diff_R0_values)) +
    # Bins for x and y
    stat_bin2d(breaks = list(x = seq(x_min, x_max, by = x_width),
                             y = seq(y_min, y_max, by = y_width))) +
    # Colour bar
    scale_fill_viridis_c(name = "No. of Locations", trans="log10") + #log scale makes it easier to interpret, adjust accordingly
    # Limits and box
    coord_cartesian(xlim = c(floor(x_min), ceiling(x_max)), ylim = c(floor(y_min), ceiling(y_max))) +

    labs(x = "Altitude (m a.s.l.)",
         y = "Change in Suitability (days)") +
    
    # Add mean points + SD error bars per elevation bin
    geom_point(data = stats_df, 
               aes(x = elev_mid, y = mean_R0_diff),
               color = "red", size = 2, inherit.aes = FALSE) +
    geom_errorbar(data = stats_df,
                  aes(x = elev_mid, ymin = mean_R0_diff - sem_R0_diff, ymax = mean_R0_diff + sem_R0_diff),
                  width = 0, color = "red", inherit.aes = FALSE) +
    
    # Make a frame and external tick marks
    theme_minimal() +
    theme(
      panel.border = element_rect(fill = NA, color = "black", size = 1),  # Box frame
      axis.ticks = element_line(color = "black"),  # External tick marks
      axis.ticks.length = unit(0.2, "cm"),    # Longer ticks if desired
      axis.title = element_text(size = 16),
      axis.text = element_text(size = 14),
      legend.title = element_text(size = 16),   # Legend title
      legend.text = element_text(size = 14)     # Legend tick labels
      
    ) +
    
    # ticks on x-axis
    scale_x_continuous(
      breaks = seq(x_min, x_max, by = (x_max-x_min)/x_tick_divisions), #setting 5 divisions on the x-axis
      expand = c(0, 0)  # No padding around plot area
    ) +

    # ticks on y-axis
    scale_y_continuous(
      breaks = seq(y_min, y_max, by = (y_max-y_min)/y_tick_divisions), #setting 5 divisions on the x-axis
      expand = c(0, 0)  # No padding around plot area
    ) +
    
    # Make color scale longer/wider
    guides(fill = guide_colorbar(
      barwidth = 2,    # Width (horizontal size)
      barheight = 20,  # Height (vertical length)
      title.position = "right",
      title.theme = element_text(angle = 90, hjust=0.5, vjust=0.5),
    ))
  
  # Save or display locally
  if (!is.null(output_path)) {
    png(output_path, width = 1200, height = 1200, res = 200)
    print(p)
    dev.off()
    message("Plot saved to: ", output_path)
  } else {
    print(p)
  }
  
  return(p)
}
