Climate_grid_20230=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/climate/West Nile Climate Scenario data/CH2018_tas_SMHI-RCA_NORESM_EUR44_RCP85_QMgrid_1981-2099restrict_2020_2030.nc")

df_Climate_2030 = as.data.frame(Climate_grid_20230, xy=TRUE, na.rm=TRUE)
df_Climate_2030
Climate_grid_20230

#I want to put all the climate data files for 2030 into one file (original data
#was 68 files, each is one pixel of Switzerland)

install.packages("ncdf4")
install.packages("raster")
library(ncdf4)
library(raster)


setwd("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/climate/West Nile Climate Scenario data")
climate_files_2030 <- list.files(pattern = "*.nc", full.names = TRUE)
climate_files_2030
rstack <- stack()
for (file in climate_files_2030) {
  rstack <- stack(rstack, raster(file))
}

rstack
