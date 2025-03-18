#The objective of this script is to create a temperature raster that has the
#the data from the period that you want. The original temperature data
#is the TabsD dataset from météosuisse, which is the average daily temperature
#1.1.2000 to 31.12.2023.

library(terra)
library(lubridate)

obs_temp=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/climate/other_raw_data/Combined_TabsD.swiss.lv95_20000101_20240229.nc")

obs_temp
year(time(obs_temp))
index_layers=which(year(time(obs_temp))%in%seq(2019,2023))

obs_temp=obs_temp[[index_layers]]
writeRaster(obs_temp, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/climate/current_model/obs_temp_19_23.nc")




avrg=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/climate/new_climate_scenarios_avg_yr/CH2018_2030_2040_avgr_RCP26.nc")
index_layers=which(year(time(obs_temp))==2022)
obs_temp=obs_temp[[year(time(obs_temp))==2022]]

diff_rast=avrg-obs_temp

month_index=month(time(obs_temp))
plot(tapp(diff_rast,month_index,"mean"),range=c(-10,10))

plot(global(diff_rast,"mean",na.rm=T)$mean)

sum(global(diff_rast,"mean",na.rm=T)$mean)
