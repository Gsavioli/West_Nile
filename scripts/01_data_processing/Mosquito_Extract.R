#### Master's thesis R code
#### Reda Zahri 21.03.25
#### Preprocessing of the mosquito abundance file
rm(list=ls())

#importing modules
library(terra)

#setting working directory
setwd("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/")

#setting the path of the mosquito data
mosquito_path <- "data/raw/mosquito/culex_2000_2023_modified_larvae_threshold0999.nc"

#importing the corresponding raster
mosquito <- rast(mosquito_path)

#selecting only active vectors, i.e. adults (adults that are not in diapause)
mosquito_adults<-mosquito[[which(grepl("adult",names(mosquito))&!grepl("diap",names(mosquito)))]]

#processing mosquito data for the period 2004-2023
start_date <- as.Date("2004-01-01") 
end_date <- as.Date("2023-12-31")
mosquito_start_date <- as.Date("2000-01-01") #start date in the NetCDF original file

#extracting the mosquito data index for the corresponding period
all_dates <- seq(mosquito_start_date, end_date, by = "day")
target_indices <- which(all_dates >= start_date & all_dates <= end_date)

#applying the index to extract the correct period
mosquito_adults_selected <- mosquito_adults[[target_indices]]

#save the results
writeCDF(mosquito_adults_selected, "data/processed/mosquito/mosquito_adults_2004_2023.nc", overwrite = TRUE)

# ---------------------------------------------------------------------------------------------------- #
#doing the same for the future  RCP scenarios, i.e. for the abundance of mosquitoes for the period 2030-2039
#automate the process in a for loop
#setting the path of the mosquito data files
rcp_files <- list(
  RCP26 = "G:/VPHI/Epi/1 Projects/1 Projects current/145_West Nile CH (Savioli, Goepp, Magouras)/2.MODELLING/data/raw/mosquito/culex_2025_2040_modified_larvae_threshold0999_RCP26.nc",
  RCP45 = "G:/VPHI/Epi/1 Projects/1 Projects current/145_West Nile CH (Savioli, Goepp, Magouras)/2.MODELLING/data/raw/mosquito/culex_2025_2040_modified_larvae_threshold0999_RCP45.nc",
  RCP85 = "G:/VPHI/Epi/1 Projects/1 Projects current/145_West Nile CH (Savioli, Goepp, Magouras)/2.MODELLING/data/raw/mosquito/culex_2025_2040_modified_larvae_threshold0999_RCP85.nc"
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
  
  #selecting only active vectors, i.e. adults (adults that are not in diapause)
  mosquito_adults <- mosquito[[which(grepl("adult", names(mosquito)) & !grepl("diap", names(mosquito)))]]
  
  #generate a full sequence of dates from the raster start date to end of 2040
  all_dates <- seq(mosquito_start_date, as.Date("2040-12-31"), by = "day")
  
  #get indices corresponding to the period 2030–2039
  target_indices <- which(all_dates >= start_date & all_dates <= end_date)
  
  #subset the raster to only include selected dates
  mosquito_adults_selected <- mosquito_adults[[target_indices]]
  
  #define output filename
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
