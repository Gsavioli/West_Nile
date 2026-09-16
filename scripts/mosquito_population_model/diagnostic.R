library(terra)
library(ncdf4)
library(lattice)



a=rast("data/culex_2018_2019.nc")
diap=a[[grepl("adult",names(a))&!grepl("diap",names(a))]]
library(lubridate)

time_frame=seq(as.Date("2018-1-1"),as.Date("2019-12-31"),by=1)
year_rast=year(time_frame)
plot(log(tapp(diap,year_rast,mean,na.rm=T)),range=c(0,15))
plot(global(diap,mean,na.rm=T)$mean~seq(1,nlyr(diap)))

min_temp=rast("data/minimal_ncdf/Clean_observed/Combined_TminD.swiss.lv95_20000101_20240229.nc")
min_temp=min_temp[[which(time(min_temp)%in%time_frame)]]

max_temp=rast("data/minimal_ncdf/Clean_observed/Combined_TmaxD.swiss.lv95_20000101_20240229.nc")
max_temp=max_temp[[which(time(max_temp)%in%time_frame)]]

precip=rast("data/minimal_ncdf/Clean_observed/Combined_PrecipD.swiss.lv95_20000101_20240229.nc")
precip=precip[[which(time(precip)%in%time_frame)]]

plot(tapp(min_temp,year_rast,mean,na.rm=T),range=c(0,10))
plot(tapp(max_temp,year_rast,mean,na.rm=T),range=c(5,20))
plot(tapp(precip,year_rast,mean,na.rm=T))

plot(app(max_temp,mean,na.rm=T),range=c(13,20))
plot(app(min_temp,mean,na.rm=T),range=c(5,10))
plot(app(precip,mean,na.rm=T))
plot(log(app(diap,mean))>6)

ifel(log(app(diap,mean))<6|is.na(app(diap,mean)),NA,app(precip,mean,na.rm=T))
ifel(log(app(diap,mean))<6|is.na(app(diap,mean)),NA,app(min_temp,mean,na.rm=T))
ifel(log(app(diap,mean))<6|is.na(app(diap,mean)),NA,app(max_temp,mean,na.rm=T))


ifel(log(app(diap,mean))>6|is.na(app(diap,mean))|log(app(diap,mean))<0,NA,app(precip,mean,na.rm=T))
ifel(log(app(diap,mean))>6|is.na(app(diap,mean))|log(app(diap,mean))<0,NA,app(min_temp,mean,na.rm=T))
ifel(log(app(diap,mean))>6|is.na(app(diap,mean))|log(app(diap,mean))<0,NA,app(max_temp,mean,na.rm=T))

a=rast("test_to_remove.nc")

a=rast("data/culex_2010_2023_modified_larvae_threshold0999.nc")
diap=a[[grepl("adult",names(a))&!grepl("diap",names(a))]]
diap=a[[grepl("adult_diap",names(a))]]

library(lubridate)

time_frame=seq(as.Date("2010-1-1"),as.Date("2023-12-31"),by=1)
year_rast=year(time_frame)
plot(log(tapp(diap,year_rast,mean,na.rm=T)),range=c(0,20))
plot(global(diap,mean,na.rm=T)$mean~seq(1,nlyr(diap)))
