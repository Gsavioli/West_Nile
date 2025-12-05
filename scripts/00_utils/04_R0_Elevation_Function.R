# ------------------------------------------------------------------------------
# Script:     R0 Trend and links to Elevation Functions
# Authors:    Reda Zahri
# Date:       July 2025
# Description:
#   - Create a dataframe for each pixel with its values : R0 diff and Elevation Value
#   - Plot a Graph of R0 diff vs the Elevation Value
# ------------------------------------------------------------------------------



### Plotting R0 diff vs Elevation
# Function to create a dataframe linking for each pixel, its R0 diff value and the Elevation value
R0_diff_vs_elevation <- function(diff_raster_path, elevation_raster_path, output_path = NULL) {
  # Importing processed altitude
  elevation_2km <- rast(elevation_raster_path)
  diff_raster <- rast(diff_raster_path)
  
  # Extracting values of raster
  diff_R0_values <- values(diff_raster)
  elevation_values <- values(elevation_2km)
  
  # Filtering values to discard the NAs
  valid_indices <- !is.na(diff_R0_values) & !is.na(elevation_values)
  valid_diff_R0_values <- diff_R0_values[valid_indices]
  valid_elevation_values <- elevation_values[valid_indices]
  
  # Creating dataframe before plotting
  dataframe_R0_elevation <- data.frame(
    diff_R0_values = valid_diff_R0_values,
    elevation_values = valid_elevation_values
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
plot_R0_altitude_heatmap <- function(dataframe, title=NULL, output_path=NULL) {
  #the dataframe must have two columns : one for the R0 diff between 2 bins, and one for the elevation of points
}
