#initiation, parameters are still a bit random (demography data !!)
#ASSUMPTION : all data are harmonized in terms of longitude, latitude and missing values

plot_init=T

####day parameters

#first day present in netcdf of climate
first_day_nc_climate=as.Date("2000-01-01",format="%Y-%m-%d") #just for the minifiles
# first_day_nc_climate=as.Date("1981-01-01")

#definition of the date of the begining of the simulation
day_start=as.Date("2000-01-01",format="%Y-%m-%d")

#translation into integer index starting at one
day_start_climate=as.integer(day_start-first_day_nc_climate+1)

#Note : if day start is not at the beginning of the year 
#the winter minimum temperature is biased, so that the diapausing eggs are more "efficient"

#definition of the number of day simulated
day_end=as.Date("2000-01-31",format="%Y-%m-%d")
assertthat::assert_that(day_end-day_start>0,msg = "There is an issue with the temporal range of the model :
                        the last day of simulation is equal or under the first day")
nb_days=day_end-day_start #note : it takes into account leap years

#day counter
index_day=1
assert_that(index_day==1,msg = "There is an issue with the parameter initialisation :
                        the index day is not well defined in init.R")

#TODO day of the year (add computation, take care of leap years)
day_year=yday(day_start)

####geographical parameters
lat=ncvar_get(Data_interpretation$input_nc$topo_nc, "lat")
lon=ncvar_get(Data_interpretation$input_nc$topo_nc, "lon")

#number of daily steps for temperature variation and Runge-Kutta simulations
nb_daily_step=100

carrying_capacity_scale=1000000

####netcdf parameters (will include others in statistical model)
temp_max_now=ncvar_get(Data_interpretation$input_nc$max_temp_nc, "tasmax", start = c(1, 1, day_start_climate), count = c(-1, -1, 1))
temp_min_now=ncvar_get(Data_interpretation$input_nc$min_temp_nc, "tasmin", start = c(1, 1, day_start_climate), count = c(-1, -1, 1))
precip=ncvar_get(Data_interpretation$input_nc$precip_nc, "pr", start = c(1, 1, day_start_climate), count = c(-1, -1, 1))
altitude=ncvar_get(Data_interpretation$input_nc$topo_nc,"height")

####parameters for daily temperature simulation
if(day_start_climate==1){
  temp_max_prev=temp_max_now
  precip_prev=precip
}else{
  temp_max_prev=ncvar_get(Data_interpretation$input_nc$max_temp_nc, "tasmax", start = c(1, 1, day_start_climate-1), count = c(-1, -1, 1))
  precip_prev=ncvar_get(Data_interpretation$input_nc$precip_nc, "pr", start = c(1, 1, day_start_climate-1), count = c(-1, -1, 1))
}
temp_min_next=ncvar_get(Data_interpretation$input_nc$min_temp_nc, "tasmin", start = c(1, 1, day_start_climate+1), count = c(-1, -1, 1))

####parameters for compartmental parameters

capacity=temp_max_now #random initialisation just for array structure, it is overwriten below

####compartmental values initialisation
#random initialisation for array structure
egg=temp_max_now
larvae=temp_max_now
adult=temp_max_now
adult_diap=temp_max_now

####transformation into vectors, removal of elevation>1500 and missing values in all parameters
#uses missing_management.R functions sourced in core_module

#### harmonization of missing values between all matrix
#TODO create an object to perform this in update too
harmonize_NA_array = new.env()
harmonize_NA_array$egg=egg
harmonize_NA_array$adult_diap=adult_diap
harmonize_NA_array$larvae=larvae
harmonize_NA_array$adult=adult
harmonize_NA_array$temp_max_now=temp_max_now
harmonize_NA_array$temp_min_now=temp_min_now
harmonize_NA_array$temp_max_prev=temp_max_prev
harmonize_NA_array$temp_min_next=temp_min_next

harmonize_NA_array$precip=precip
harmonize_NA_array$precip_prev=precip_prev
harmonize_NA_array$capacity=capacity
harmonize_NA_array=as.list(harmonize_NA_array)
Data_interpretation$data_to_vector$common_NA_index=harmonize_missing_values(
  harmonize_NA_array)

#grid for longitude and latitude
lon_lat_grid=expand.grid("lon"=lon,"lat"=lat)
elevation_bool=c(altitude)<6500

#the following framework only makes sense if the missing values are harmonized
#first transformation, used to extract corresponding refined latitude and longitude
refined_table=flat_NA_elevation_omit(temp_max_now,lon_lat_grid,elevation_bool,Data_interpretation$data_to_vector$common_NA_index)
refined_lat=refined_table$lat
refined_lon=refined_table$lon
temp_max_now=refined_table$value

#as the missing values are harmonized, we can just remove missing in all array 
#as we now have corresponding latitude and longitude
temp_min_now=simple_flat(temp_min_now,elevation_bool,Data_interpretation$data_to_vector$common_NA_index)
temp_min_next=simple_flat(temp_min_next,elevation_bool,Data_interpretation$data_to_vector$common_NA_index)
temp_max_prev=simple_flat(temp_max_prev,elevation_bool,Data_interpretation$data_to_vector$common_NA_index)

precip=simple_flat(precip,elevation_bool,Data_interpretation$data_to_vector$common_NA_index)
precip_prev=simple_flat(precip_prev,elevation_bool,Data_interpretation$data_to_vector$common_NA_index)

egg=simple_flat(egg,elevation_bool,Data_interpretation$data_to_vector$common_NA_index)
adult_diap=simple_flat(adult_diap,elevation_bool,Data_interpretation$data_to_vector$common_NA_index)
larvae=simple_flat(larvae,elevation_bool,Data_interpretation$data_to_vector$common_NA_index)
adult=simple_flat(adult,elevation_bool,Data_interpretation$data_to_vector$common_NA_index)

#initialisation of compartmental values
adult=rep(100,length(adult))
egg=rep(100,length(adult))
adult_diap=rep(100,length(adult))
larvae=rep(100,length(adult))
capacity=rep(100,length(adult))

if(plot_init){
  egg_array=back_to_array(egg,refined_lon,refined_lat,lon,lat)
  adult_diap_array=back_to_array(adult_diap,refined_lon,refined_lat,lon,lat)
  larvae_array=back_to_array(larvae,refined_lon,refined_lat,lon,lat)
  adult_array=back_to_array(adult,refined_lon,refined_lat,lon,lat)
  
  adult_plot = levelplot(adult_array, main=paste("Iteration", index_day-1, "adult"))
  egg_plot = levelplot(egg_array, main=paste("Iteration", index_day-1, "egg"))
  adult_diap_plot = levelplot(adult_diap_array, main=paste("Iteration", index_day-1, "egg diapausing"))
  larvae_plot = levelplot(larvae_array, main=paste("Iteration", index_day-1, "larvae"))
  grid.arrange(adult_plot, egg_plot, adult_diap_plot, larvae_plot, 
               nrow = 2)
}

#### sun parameters
sunrise_val=sunrise_func(refined_lat,day_year)
day_length=daylength(refined_lat,day_year)

#definition of dimensions of the netcdf file
lat_result=ncdim_def("lat","degree north",lat)
lon_result=ncdim_def("lon","degree",lon)
time_result=ncdim_def("time",paste("days since",day_start),0:nb_days,calendar="standard") #start at zero to save init

adult_diap_nc_var=ncvar_def("adult_diap","count",list(lon_result,lat_result,time_result),missval = NA)
adult_nc_var=ncvar_def("adult","count",list(lon_result,lat_result,time_result),missval = NA)
egg_nc_var=ncvar_def("egg","count",list(lon_result,lat_result,time_result),missval = NA)
larvae_nc_var=ncvar_def("larvae","count",list(lon_result,lat_result,time_result),missval = NA)

if(exists("output_file")) {nc_sync(output_file);nc_close(output_file);rm(output_file);gc()}
if(file.exists(output_file_path)) {
    choice <- menu(c("Yes, overwrite the file", "No, do not overwrite"),
                   title = paste("The file", output_file_path, "already exists. Do you want to overwrite it?"))

    # Process the choice
    if (choice == 1) {
      cat("Overwriting the file...\n")
      file.remove(output_file_path)
    } else {
      cat("Operation aborted. The file was not overwritten.\n")
      stop("Operation aborted. The file was not overwritten.")
      }
}

output_file=nc_create(output_file_path,list(adult_diap_nc_var,adult_nc_var,egg_nc_var,larvae_nc_var),force_v4 = T)

#save init :
adult_diap_array=back_to_array(adult_diap,refined_lon,refined_lat,lon,lat)
adult_array=back_to_array(adult,refined_lon,refined_lat,lon,lat)
egg_array=back_to_array(egg,refined_lon,refined_lat,lon,lat)
larvae_array=back_to_array(larvae,refined_lon,refined_lat,lon,lat)

ncvar_put(output_file,"adult_diap",adult_diap_array, start = c(1, 1, 1),count = c(-1,-1,1))
ncvar_put(output_file,"adult",adult_array, start = c(1, 1, 1),count = c(-1,-1,1))
ncvar_put(output_file,"egg",egg_array, start = c(1, 1, 1),count = c(-1,-1,1))
ncvar_put(output_file,"larvae",larvae_array, start = c(1, 1, 1),count = c(-1,-1,1))

#Definition of the State_vectorized environment
State_vectorized=new.env()
State_vectorized$day$index_day=index_day
State_vectorized$day$day_start_climate=day_start_climate
State_vectorized$day$nb_days=nb_days
State_vectorized$day$day_year=day_year
State_vectorized$day$day_length=day_length
State_vectorized$day$sunrise_val=sunrise_val
State_vectorized$day$day_start=day_start

State_vectorized$day$nb_daily_step=nb_daily_step

State_vectorized$mosquito_comp$egg=egg
State_vectorized$mosquito_comp$adult_diap=adult_diap
State_vectorized$mosquito_comp$larvae=larvae
State_vectorized$mosquito_comp$adult=adult

State_vectorized$environment$temp_max_now=temp_max_now
State_vectorized$environment$temp_min_now=temp_min_now
State_vectorized$environment$temp_max_prev=temp_max_prev
State_vectorized$environment$temp_min_next=temp_min_next

State_vectorized$environment$precip=precip
State_vectorized$environment$precip_prev=precip_prev
State_vectorized$environment$carrying_capacity_scale=carrying_capacity_scale

#transformation into list
State_vectorized=as.list(State_vectorized)

#update of Data_interpretation for output and passing from saving form to vectorized comput form
Data_interpretation$output_path$output_file_path=output_file_path
Data_interpretation$output_nc$output_file=output_file
Data_interpretation$lat=lat
Data_interpretation$lon=lon
Data_interpretation$vector_to_data$refined_lat=refined_lat
Data_interpretation$vector_to_data$refined_lon=refined_lon
Data_interpretation$vector_to_data$func=back_to_array
Data_interpretation$data_to_vector$func=simple_flat
Data_interpretation$data_to_vector$elevation_bool=elevation_bool

