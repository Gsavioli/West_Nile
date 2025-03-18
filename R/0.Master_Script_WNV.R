# Master Script

# Source each script in order - Script 2 is run twice, once for each year of analyiis
source("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/R/Script1-descriptives.R")

source("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/R/Script2-R0.R")
  #File paths for input climate rasters
  Year_2023 = "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/climate_R0_2023.tif"
  Year_2030 = "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/climate_R0_2030.tif"
  
  #Define outputs
  Output_2023 = "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/output/figures/R0_plot_2023.png"
  Output_2030 = "C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/output/figures/R0_plot_2030.png"
  
  # Call the functions with the specified year
  Script2_R0(Year_2023, Output_2023)
  Script2_R0(Year_2030, Output_2030)

source("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/R/Script3-Statistics.R")

print("All scripts have been executed.")

#Function in the script:

Script2_R0 <- function(raster_path, output_path) {
  
  #*code goes here*
}