library(terra)
library(lubridate)

folder_path="\\\\resstore.unibe.ch\\ispm_bci_research\\ISPM\\CCH\\Lilian\\Data\\CH2018\\Mean_temp\\"
time_span=seq(as.Date("2030-1-1"),as.Date("2039-12-31"),1)

list_raster=list.files(folder_path)
yearly_mean_list=list()

for (i in 1:length(list_raster)){
  print(paste(i,list_raster[i]))
  raster_obj=rast(paste0(folder_path,list_raster[i]))
  raster_obj=raster_obj[[time(raster_obj)%in%time_span]]
  print("loading done")
  is_na_layer=global(raster_obj,"isNA")==ncell(raster_obj)
  if(any(is_na_layer)){
    clean_raster=subset(raster_obj,which(is_na_layer),negate=T)
  }else clean_raster=raster_obj
  
  print("NA removal done")
  t_day=yday(time(clean_raster))
  
  yearly_mean=tapp(clean_raster,index=t_day,fun="mean")
  yearly_mean=yearly_mean[[-366]] #removal of leap day of leap years
  yearly_mean_list[[i]]=yearly_mean
  print("done")
}

global_mean=yearly_mean_list[[1]]
for (i in 2:length(yearly_mean_list)){
  global_mean=global_mean+yearly_mean_list[[i]]
}

global_mean=global_mean/68
#return the month (1,2,3,4....12) fr each of 365 days o the year 2023, then
#get the mean value (temp) per month of the year
f=month(seq(as.Date("2023-1-1"),as.Date("2023-12-31"),1))
plot(tapp(global_mean,f,fun="mean"),range=c(-15,30))

writeCDF(global_mean,"../../File_giulia/CH2018_2030_2040_avgr.nc")




time(temp_raster)
month(temp_raster)

dates <- time(temp_raster)
months <- month(as.Date(dates))



