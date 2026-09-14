#BACKGROUND---------------------------------------------------------------------
# Script:     Mosquito Extract
# Authors:    Reda Zahri, Giulia Savioli
# Date:       March 2025, August 2026
# Description:
#   - Preprocessing of the mosquito abundance file
#<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<

#0. Initialisation----
#importing modules
library(terra)
library(ncdf4)
library(ggplot2)
library(tidyterra)  # bridges SpatRaster <-> ggplot2 (geom_spatraster, etc.)
library(scales)      # for scientific notation legend labels


#setting working directory
setwd("C:/Users/gs20v219/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

#setting the path of the mosquito data
mosquito_path <- "data/raw/mosquito/culex_2000_2023_modified_larvae_threshold0999.nc"

#importing the corresponding raster
mosquito <- rast(mosquito_path)

#selecting only active vectors, i.e. adults (adults that are not in diapause)
mosquito_adults<-mosquito[[which(grepl("adult",names(mosquito))&!grepl("diap",names(mosquito)))]]

#1. Data Processing----

##1.1. Period 2004-2023----
#processing mosquito data for the period 2004-2023
start_date <- as.Date("2004-01-01") 
end_date <- as.Date("2023-12-31")
mosquito_start_date <- as.Date("2000-01-01") #start date in the NetCDF original file

#extracting the mosquito data index for the corresponding period
all_dates <- seq(mosquito_start_date, end_date, by = "day")
target_indices <- which(all_dates >= start_date & all_dates <= end_date)

#applying the index to extract the correct period
mosquito_adults_selected <- mosquito_adults[[target_indices]]

#save the results raster
writeCDF(mosquito_adults_selected, "data/processed/mosquito/mosquito_adults_2004_2023.nc", overwrite = TRUE)

# ---------------------------------------------------------------------------------------------------- #

##1.2. Future scenarios 2030-2039----

#doing the same for the future  RCP scenarios, i.e. for the abundance of mosquitoes for the period 2030-2039
#automate the process in a for loop
#setting the path of the mosquito data files
rcp_files <- list(
  RCP26 = "data/raw/mosquito/culex_2025_2040_modified_larvae_threshold0999_RCP26.nc",
  RCP45 = "data/raw/mosquito/culex_2025_2040_modified_larvae_threshold0999_RCP45.nc",
  RCP85 = "data/raw/mosquito/culex_2025_2040_modified_larvae_threshold0999_RCP85.nc"
)

#processing mosquito data for the period 2030-2039
start_date <- as.Date("2030-01-01")
end_date <- as.Date("2039-12-31")
mosquito_start_date <- as.Date("2025-01-01")  # start date in the NetCDF files

# Loop over each RCP file
for (scenario in names(rcp_files)) {
  
  #load the mosquito NetCDF raster for the given RCP scenario
  mosquito_path <- rcp_files[[scenario]]
  mosquito <- rast(mosquito_path)
  
  #selecting only active vectors, i.e. adults (adult females that are not in diapause)
  mosquito_adults <- mosquito[[which(grepl("adult", names(mosquito)) & !grepl("diap", names(mosquito)))]]
  
  #generate a full sequence of dates from the raster start date to end of 2040
  all_dates <- seq(mosquito_start_date, as.Date("2040-12-31"), by = "day")
  
  #get indices corresponding to the period 2030–2039
  target_indices <- which(all_dates >= start_date & all_dates <= end_date)
  
  #subset the raster to only include selected dates
  mosquito_adults_selected <- mosquito_adults[[target_indices]]
  
  #define output file name
  output_filename <- paste0("data/processed/mosquito/mosquito_adults_2030_2039_", scenario, ".nc")
  
  # Write the processed raster to NetCDF
  writeCDF(
    mosquito_adults_selected,
    filename = output_filename,
    varname = "adult_abundance",
    overwrite = TRUE
  )
  
  message("Processed and saved: ", scenario)
}

# ---------------------------------------------------------------------------------------------------- #

#2. Plots----
#making abundance plots for adult mosquitoes

#load rasters
r <- rast("data/processed/mosquito/mosquito_adults_2004_2023.nc")
r26 <- rast("data/processed/mosquito/mosquito_adults_2030_2039_RCP26.nc")
r45 <- rast("data/processed/mosquito/mosquito_adults_2030_2039_RCP45.nc")
r85 <- rast("data/processed/mosquito/mosquito_adults_2030_2039_RCP85.nc")

#Plotting function
mosquito_plot <- function(raster, name, output_dir = ".", legend_title = "Adults",
                          width = 1720, height = 1000, dpi = 200) {
  
  # Collapse daily layers into 12 monthly means (averaging over all years)
  monthly_mean <- tapp(raster, index = "months", fun = mean, na.rm = TRUE)
  # Give the layers readable names, in calendar order
  names(monthly_mean) <- month.abb
  # Shared scale: 0 to the max value found across all 12 panels
  max_val <- max(values(monthly_mean), na.rm = TRUE)
  
  # Build the plot
  plt <- ggplot() +
    geom_spatraster(data = monthly_mean) +
    facet_wrap(~lyr, ncol = 4) +  # lyr = the layer/month name column tidyterra creates
    scale_fill_viridis_c(
      name = legend_title,
      limits = c(0, max_val),
      labels = scales::label_number(),
      na.value = "transparent",
      trans = scales::pseudo_log_trans(base = 10)  # log-like, but handles 0
    ) +
    theme_minimal() +
    theme(
      legend.title = element_text(angle = 90, hjust = 0.5, size = 14),
      strip.text = element_text(face = "bold"),
      axis.title = element_blank(),
      axis.text = element_text(size = 7)
    ) +
    guides(
      fill = guide_colorbar(
        title.position = "left",
        barwidth = 1.5,    # Make the width larger
        barheight = 20,   # Increase the height for better visibility
        # Box around the entire scale + external ticks
        frame.colour = "black",        # border around scale
        frame.linewidth = 0.5,
        ticks.colour = "black"        # tick mark color
        ))
  
  # Create output folder if it doesn't exist yet
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
  out_file <- file.path(output_dir, paste0("mosquito_", name, ".png"))
  
  # Save to file
  ggsave(out_file, plot = plt, width = width, height = height, units = "px", dpi = dpi)
  message("Plot saved to: ", out_file)
  
  # Also print to the active graphics device (e.g. RStudio viewer)
  print(plt)
  
  invisible(plt)
}

mosquito_plot(r, "2004_2023", output_dir = "output/01_data_processing/mosquito", legend_title = "Adults",
              width = 1720, height = 1000, dpi = 200)

mosquito_plot(r26, "RCP26", output_dir = "output/01_data_processing/mosquito", legend_title = "Adults",
              width = 1720, height = 1000, dpi = 200)

mosquito_plot(r45, "RCP45", output_dir = "output/01_data_processing/mosquito", legend_title = "Adults",
              width = 1720, height = 1000, dpi = 200)

mosquito_plot(r85, "RCP85", output_dir = "output/01_data_processing/mosquito", legend_title = "Adults",
              width = 1720, height = 1000, dpi = 200)
