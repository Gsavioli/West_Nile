library(Rcpp)
library(lattice)
library(gridExtra)
library(ncdf4)
library(assertthat)
library(lubridate)
library(progress)

#TODO !!!!!!!!!!!!!!!!! management of leap years in climate netcdf !!!
#problem of random missing value to correct 360 days RCM and leap years

folder="Culex_Population_Model/"

######## load functions
source(paste0(folder,"mosq_dev.R"))
source(paste0(folder,"day_variables.R"))
source(paste0(folder,"missing_management.R"))
sourceCpp(paste0(folder,"CPP_functions/runge_kutta_cpp.cpp"))

######## load data
source(paste0(folder,"create_data_env.R"))

######## initial values in computational core

output_file_path="data/Culex_model/culex_test.nc"
source(paste0(folder,"init.R"))

######## computation of sequence of updates

source(paste0(folder,"update_function.R"))
plot_iteration=F
State_end=run_simulation_for(State_vectorized,Data_interpretation,plot_iteration)



# library(terra)
# library(lubridate)
# a=rast("data/Culex_model/culex_2025_2040_modified_larvae_threshold0999_RCP85.nc",subds="adult")
# 
# b=rast("data/Culex_model/culex_2025_2040_modified_larvae_threshold0999_RCP26.nc",subds="adult")
# 
# c=rast("data/Culex_model/culex_2000_2023_modified_larvae_threshold0999.nc",subds="adult")
# 
# d=rast("../../File_giulia/Precip_raw/CH2018_2025_2040_avgr_RCP85_precip.nc")
# e=rast("../../File_giulia/Precip_raw/CH2018_2025_2040_avgr_RCP26_precip.nc")
# 
# plot(tapp(d,month(time(d)),"median"))
# plot(tapp(d,month(time(d)),"median")-tapp(e,month(time(e)),"median"))
# 
# 
# 
# ?tapp
# ?subset
# month_egg=log10(tapp(a["adult"],month(time(a["adult"])),"median"))
# values=as.vector(month_egg)
# subst(month_egg,values[values<0],0)
# terra::plot(month_egg,range=c(0,8),fill_range=T)
# plot(log(unlist(global(month_egg,fun=median,na.rm=T))))
# 
# 
# month_egg_a=log10(tapp(a["adult"],month(time(a["adult"])),"median"))
# month_egg_b=log10(tapp(b["adult"],month(time(b["adult"])),"median"))
# month_egg_c=log10(tapp(c["adult"],month(time(c["adult"])),"median"))
# 
# plot(month_egg_a-month_egg_b)
# plot(month_egg_b-month_egg_c,range=c(-3,3))
# 
# 
# ?global



# SOURCE OF NEW MOSQUITO LARVAE MORTALITY : 
# DOI: 10.1080/00222933.2011.590946
# 
# temp_range=seq(0,20,length.out=1000)
# plot(mosq_mort_larvae(temp_range)~temp_range)
# 
# mosq_mort_larvae <- function(Temp) {
#   sapply(Temp, function(temp) {
#     mort <- (31 - 3.7 * temp) / ((temp - 8.7) * (temp - 36.4))
#     min(mort, 1.0)
#   })
# }
# temp_range=seq(0,40,length.out=1000)
# plot(mosq_mort_larvae(temp_range)~temp_range)
# 
# # Data
# data <- data.frame(
#   Temp = c(7, 10, 15, 20, 25, 30, 33),
#   Obs = 1-c(0.0, 50.0, 39.6, 49.4, 76.4, 28.8, 1.6)/100
# )
# model_quadratic=lm(Obs~Temp+I(Temp**2),data=data)
# plot(predict(model_quadratic,newdata = data.frame(Temp=5:30)))
# 
# plot(Obs~Temp,data=data);lines(predict(model_quadratic,newdata = data.frame(Temp=5:30))~seq(5,30))
# 
# mosq_mort_larvae=function(Temp){
#   Temp=Temp
#   return(pmin(1.0,1.692850-0.132339*Temp+0.003312*Temp**2))
# }
# 
# (1-c(0.0, 50.0, 39.6, 49.4, 76.4, 28.8, 1.6)/100)*c(48,48,48,158,144,240,128)
# 
# Obs=c(rep(1,48),rep(1,24),rep(0,24),rep(1,29),rep(0,19),rep(1,80),
#       rep(0,78),rep(1,34),rep(0,110),rep(1,171),rep(0,69),rep(1,126),rep(0,2))
# Temp=c(rep(7,48),rep(10,48),rep(15,48),rep(20,158),rep(25,144),rep(30,240),rep(33,128))
# 
# 
# data2=data.frame(Temp=Temp,Obs=Obs)
# plot(as.factor(data2$Obs)~as.factor(data2$Temp))
# model_binom=glm(Obs~Temp+I(Temp**2),family="binomial")
# 
# plot(predict(model_binom,newdata = data.frame(Temp=5:30),type="response"))
# 
# plot(Obs~Temp,data=data,xlim=c(0,40));lines(predict(model_binom,newdata = data.frame(Temp=0:35),type="response")~seq(0,35))
# 
