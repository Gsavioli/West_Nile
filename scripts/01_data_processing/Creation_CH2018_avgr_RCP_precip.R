#BACKGROUND---------------------------------------------------------------------
# Script:     Creation_CH2018_avgr_RCP_precip.R
# Authors:    Lilian Goepp
# Date:       March 2024
# Description:
#   - Creating a file for each RCP scenario for daily precipitation, based on
# the average of multiple climate models. 
#   - input data from CH2018 framework provided by MeteoSwiss.
#<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<


library(terra)
library(lubridate)

folder_path = "\\\\resstore.unibe.ch\\ispm_bci_research\\ISPM\\CCH\\Lilian\\Data\\CH2018\\Precipitation\\"
time_span = seq(as.Date("2030-1-1"), as.Date("2039-12-31"), 1)

# Helper function to process rasters by RCP type
process_rcp_rasters <- function(rcp_type, folder_path, time_span) {
  list_raster = list.files(folder_path, pattern = rcp_type)
  yearly_mean_list = list()
  
  for (i in 1:length(list_raster)) {
    print(paste(i, list_raster[i]))
    raster_obj = rast(paste0(folder_path, list_raster[i]))
    raster_obj = raster_obj[[time(raster_obj) %in% time_span]]
    print("Loading done")
    
    is_na_layer = global(raster_obj, "isNA") == ncell(raster_obj)
    if (any(is_na_layer)) {
      clean_raster = subset(raster_obj, which(is_na_layer), negate = TRUE)
    } else {
      clean_raster = raster_obj
    }
    print("NA removal done")
    
    t_day = yday(time(clean_raster))
    yearly_mean = tapp(clean_raster, index = t_day, fun = "mean")
    yearly_mean = yearly_mean[[-366]]  # Remove leap day
    
    #add the variable name to yearly_mean
    varnames(yearly_mean)=varnames(clean_raster)
    yearly_mean_list[[i]] = yearly_mean
    print("Processing done")
  }
  
  global_mean = yearly_mean_list[[1]]
  for (i in 2:length(yearly_mean_list)) {
    global_mean = global_mean + yearly_mean_list[[i]]
  }
  
  global_mean = global_mean / length(yearly_mean_list)
  return(global_mean)
}

# Process RCP categories
rcp_categories = c("RCP26", "RCP85", "RCP45")
output_files = c("CH2018_2030_2040_avgr_RCP26_Precip.nc", 
                 "CH2018_2030_2040_avgr_RCP85_Precip.nc", 
                 "CH2018_2030_2040_avgr_RCP45_Precip.nc")
output_folder="../../File_giulia/Precip/"

source("Utils/save_ncdf_terra.R")
for (i in 1:length(rcp_categories)) {
  rcp_global_mean = process_rcp_rasters(rcp_categories[i], folder_path, time_span)
  f = month(seq(as.Date("2023-1-1"), as.Date("2023-12-31"), 1))
  plot(tapp(rcp_global_mean, f, fun = "mean"), range = c(-15, 30), 
       main = paste("Monthly Mean Precipitation for", rcp_categories[i]))
  save_ncdf_terra(rcp_global_mean,name_var=varnames(rcp_global_mean),file_path = paste0(output_folder, output_files[i]))
}



a=rast(paste0(output_folder, output_files[1]))
b=rast(paste0(output_folder, output_files[2]))
c=rast(paste0(output_folder, output_files[3]))
rcp26minus45=global(a-b,fun=median,na.rm=T)$global
rcp45minus85=global(b-c,fun=median,na.rm=T)$global
plot(rcp26minus45,main=mean(rcp26minus45))
plot(rcp45minus85,main=mean(rcp45minus85))
?global

obs=rast("data/minimal_ncdf/Clean_observed/Combined_TabsD.swiss.lv95_20000101_20240229.nc")

diff_year=vector(length = 23)
for(i in 1:23){
  print(i)
  index_2022=which(year(time(obs))==i+2000)
  t=obs[[index_2022]]
  rcp26minusobs22=global(c-t,fun=median,na.rm=T)$global
  # plot(rcp26minusobs22,main=mean(rcp26minusobs22))
  diff_year[i]=mean(rcp26minusobs22)
}
plot(diff_year)
sum(diff_year)
