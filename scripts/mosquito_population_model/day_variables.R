library(geosphere)

#compute time of sunrise
#MOUNTAINOUS AREA
sunrise_func= function(latitude,day_year){
  Phi <- asin(0.39795 * cos(0.2163108 + 2 * atan(0.9671396 * tan(0.0086 * (day_year - 186)))))
  lat_rad=pi*latitude/180
  return((12/pi) * acos(sin(lat_rad) * sin(Phi) / (cos(lat_rad) * cos(Phi))))
}

# computation of temperature pattern over the day,
# using a vector of sunrise depending on latitude (starting with low latitude)
# faire un plot
daily_temp_comput=function(sunrise,t_max,t_max_1,t_min,t_min_1,n_step){
  hours=1:n_step*24/n_step
  result=array(0,dim=(c(dim(t_max),n_step)))
  for (i in 1:n_step){
    if(hours[i]<=14){
      col_before_sunset=which(hours[i]<sunrise)
      col_after_sunset=which(hours[i]>=sunrise)
      
      if (length(col_before_sunset)==1){result[,col_before_sunset,i]=(t_max_1[,col_before_sunset] + t_min[,col_before_sunset]) / 2 + 
        (t_max_1[,col_before_sunset] - t_min[,col_before_sunset])/2*cos(pi * (hours[i] + 10) / (10 + sunrise[col_before_sunset]))
      }else if(length(col_before_sunset)>1){
        result[,col_before_sunset,i]=(t_max_1[,col_before_sunset] + t_min[,col_before_sunset]) / 2 + 
          sweep((t_max_1[,col_before_sunset] - t_min[,col_before_sunset])/2,2 ,cos(pi * (hours[i] + 10) / (10 + sunrise[col_before_sunset])),"*")
      }
      if(length(col_after_sunset)==1){ result[,col_after_sunset,i]=(t_max[,col_after_sunset] + t_min[,col_after_sunset]) / 2 - 
        (t_max[,col_after_sunset] - t_min[,col_after_sunset])/2*cos(pi * (hours[i] - sunrise[col_after_sunset]) / (14 - sunrise[col_after_sunset]))
      }else if(length(col_after_sunset)>1){
        result[,col_after_sunset,i]=(t_max[,col_after_sunset] + t_min[,col_after_sunset]) / 2 - 
          sweep((t_max[,col_after_sunset] - t_min[,col_after_sunset]), 2, 1/2*cos(pi * (hours[i] - sunrise[col_after_sunset]) / (14 - sunrise[col_after_sunset])),"*")
      }
      
    }else{
      result[,,i]=(t_max + t_min_1) / 2 +sweep((t_max - t_min_1)/2, 2,cos(pi * (hours[i] - 14) / (10 + sunrise)),"*")
    }
  }
  return(result)
}

# OLD VERSION : only one sunrise
# daily_temp=function(sunrise,t_max,t_max_1,t_min,t_min_1,n_step){
#   hours=1:n_step*24/n_step
#   result=vector(length = n_step)
#   result[hours<sunrise]=(t_max_1 + t_min) / 2 +
#     (t_max_1 - t_min) / 2 *cos(pi * (hours[hours<sunrise] + 10) / (10 + sunrise))
#   result[hours>=sunrise&hours<14]=(t_max + t_min) / 2 -
#     (t_max - t_min) / 2 *cos(pi * (hours[hours>=sunrise&hours<14] - sunrise) / (14 - sunrise))
#   result[hours>=14]=(t_max + t_min_1) / 2 +
#     (t_max - t_min_1) / 2 *cos(pi * (hours[hours>=14] - 14) / (10 + sunrise))
#   return(result)
# }
# hours = (1:100*24/100)
# plot(daily_temp(8,25,20,15,13,100)~hours,ylab = "Daily temperature",xlab = "hours of the day")

#NEWER VERSION : adaptation to vector framework
daily_temp=function(sunrise,t_max,t_max_1,t_min,t_min_1,n_step){
  hours=1:n_step*24/n_step
  result=array(0,dim=(c(length(sunrise),n_step)))
  for (i in 1:length(sunrise)){
    result[i,hours<sunrise[i]]=(t_max_1[i] + t_min[i]) / 2 +
      (t_max_1[i] - t_min[i]) / 2 *cos(pi * (hours[hours<sunrise[i]] + 10) / (10 + sunrise[i]))
    result[i,hours>=sunrise[i]&hours<14]=(t_max[i] + t_min[i]) / 2 -
      (t_max[i] - t_min[i]) / 2 *cos(pi * (hours[hours>=sunrise[i]&hours<14] - sunrise[i]) / (14 - sunrise[i]))
    result[i,hours>=14]=(t_max[i] + t_min_1[i]) / 2 +
      (t_max[i] - t_min_1[i]) / 2 *cos(pi * (hours[hours>=14] - 14) / (10 + sunrise[i]))
  }
  return(result)
}
