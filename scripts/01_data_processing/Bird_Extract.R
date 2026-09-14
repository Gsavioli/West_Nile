#BACKGROUND---------------------------------------------------------------------
# Script:     Bird_Extract - Bird data pre-processing
# Authors:    Giulia Savioli and Reda Zahri
# Date:       July 2024, March 2025, August 2026
# Description:
#   - pre-processing the bird abundance files (from nesting pairs to adult bird density)
#<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<


#0.Initialisation----
# Load required library
library(terra)

#setting working directory
setwd("C:/Users/gs20v219/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

# Load bird data (in nesting pairs, 1x1 km resolution, supplied by Vogelwarte)
amsel <- rast("data/raw/bird/amsel.tif")
elster <- rast("data/raw/bird/elster.tif")
haussperling <- rast("data/raw/bird/haussperling.tif")
stockente <- rast("data/raw/bird/stockente.tif")
nebelkraehe <- rast("data/raw/bird/nebelkrähe.tif")
# Load also temperature data as a reference grid
ref_grid <- rast ("data/raw/temperature/CH2018_2030_2040_avgr_RCP26.nc")

#1. Harmonise bird data----
# Sum the different species to obtain total nesting pairs per pixel
Bird_grid <- amsel + elster + haussperling + stockente + nebelkraehe
names(Bird_grid) <- "NestingPairs"

# Define CRS (CH1903 / LV03: EPSG 21781), then reproject to WGS84 (EPSG:4326)
crs(Bird_grid) <- "EPSG:21781"
Bird_grid <- project(Bird_grid, "EPSG:4326")

# Multiply by 2 to approximate the number of adult birds (2 parents per nesting pair)
Bird_grid <- Bird_grid * 2
names(Bird_grid) <- "AdultBirds"

# Resample the raster to match the resolution and extent of the reference grid (2x2 km),
# summing values to reflect total adult bird density per 2x2 km cell
harmonised_bird <- resample(Bird_grid, y = ref_grid, method = "sum")

# Save the harmonised bird raster
writeRaster(harmonised_bird, "data/processed/bird/harmonised_bird.tif", overwrite = TRUE)


#2. Plots----
#plot and save

#multiply the rasters by 2, to get number of individuals, and convert to correct crs

bird_plot_rast <- function(raster){
  raster <- raster*2
  crs(raster) <- "EPSG:21781"
  raster <- project(raster, "EPSG:4326")
}


bird_plot <- function(bird_plot_rast, name, output_dir = "", legend_title = "",
                      plot_title = "",
                      width = 1720, height = 1000, dpi = 200) {
  
# Build the plot
plt <- ggplot()+
  geom_spatraster(data = bird_plot_rast) +
  scale_fill_viridis_c(
    name = legend_title,
    na.value = "transparent",
      ) +
  ggtitle(plot_title) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 18),
    legend.title = element_text(angle = 90, hjust = 0.5, size = 16),
    legend.text = element_text(size=12),
    strip.text = element_text(face = "bold"),
    axis.title = element_blank(),
    axis.text = element_text(size = 12),
    panel.grid = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.7)
  ) +
  guides(
    fill = guide_colorbar(
      title.position = "left",
      barwidth = 1.5,    # Make the width larger
      barheight = 22,   # Increase the height for better visibility
      # Box around the entire scale + external ticks
      frame.colour = "black",        # border around scale
      frame.linewidth = 0.5,
      ticks.colour = "black"        # tick mark color
    )
  )# Create output folder if it doesn't exist yet
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
  out_file <- file.path(output_dir, paste0("Fig_S_5_",name, ".png"))

  # Save to file
  ggsave(out_file, plot = plt, width = width, height = height, units = "px", dpi = dpi)
  message("Plot saved to: ", out_file)

  # Also print to the active graphics device (e.g. RStudio viewer)
  print(plt)
  invisible(plt)

}

# Lookup table: German variable name -> English plot title
bird_info <- list(
  list(var = "amsel",         name = "amsel",         title = "Blackbird"),
  list(var = "elster",        name = "elster",        title = "Magpie"),
  list(var = "haussperling",  name = "haussperling",  title = "House Sparrow"),
  list(var = "stockente",     name = "stockente",     title = "Mallard Duck"),
  list(var = "nebelkraehe",   name = "nebelkraehe",   title = "Hooded Crow")
)

output_dir <- "output/01_data_processing/bird"

bird_plots <- list()  # collect plot objects here, e.g. for combining later

for (b in bird_info) {
  raw_raster <- get(b$var)                    # fetch the actual raster object by name
  rast_processed <- bird_plot_rast(raw_raster)
  
  bird_plots[[b$name]] <- bird_plot(
    rast_processed,
    name = b$name,
    output_dir = output_dir,
    plot_title = b$title,
    legend_title = "Individual birds"
  )
}

# Handle the "total" plot separately, since it skips bird_plot_rast()
bird_plots[["harmonised_bird"]] <- bird_plot(
  harmonised_bird,
  name = "harmonised_bird",
  output_dir = output_dir,
  plot_title = "Total",
  legend_title = "Individual birds"
)


