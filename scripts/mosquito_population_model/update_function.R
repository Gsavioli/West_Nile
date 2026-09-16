# library(lattice)
# library(gridExtra)
plot_compartment=function(adult_array,egg_array,adult_diap_array,larvae_array,index_day){
  Sys.sleep(0.5)#to let the time to the graph to get displayed
  
  adult_plot = levelplot(adult_array, main=paste("Iteration", index_day, "adult"))
  egg_plot = levelplot(egg_array, main=paste("Iteration", index_day, "egg"))
  egg_diap_plot = levelplot(adult_diap_array, main=paste("Iteration", index_day, "adult diapausing"))
  larvae_plot = levelplot(larvae_array, main=paste("Iteration", index_day, "larvae"))
  
grid.arrange(adult_plot, egg_plot, egg_diap_plot, larvae_plot, 
               nrow = 2)
}

save_function=function(State_vectorized,Data_interpretation,plot_iteration){

  back_to_array=Data_interpretation$vector_to_data$func
  refined_lon=Data_interpretation$vector_to_data$refined_lon
  refined_lat=Data_interpretation$vector_to_data$refined_lat
  lat=Data_interpretation$lat
  lon=Data_interpretation$lon
  
  output_file=Data_interpretation$output_nc$output_file
  
  egg_array=back_to_array(State_vectorized$mosquito_comp$egg,refined_lon,refined_lat,lon,lat)
  adult_diap_array=back_to_array(State_vectorized$mosquito_comp$adult_diap,refined_lon,refined_lat,lon,lat)
  larvae_array=back_to_array(State_vectorized$mosquito_comp$larvae,refined_lon,refined_lat,lon,lat)
  adult_array=back_to_array(State_vectorized$mosquito_comp$adult,refined_lon,refined_lat,lon,lat)
  
  if(plot_iteration)plot_compartment(adult_array,egg_array,adult_diap_array,larvae_array,
                                     State_vectorized$day$index_day)
  
  #we add +1 to index day so that we save the intitiation arrays
  ncvar_put(output_file,"adult_diap",adult_diap_array, start = c(1, 1, State_vectorized$day$index_day+1),count = c(-1,-1,1))
  ncvar_put(output_file,"adult",adult_array, start = c(1, 1, State_vectorized$day$index_day+1),count = c(-1,-1,1))
  ncvar_put(output_file,"egg",egg_array, start = c(1, 1, State_vectorized$day$index_day+1),count = c(-1,-1,1))
  ncvar_put(output_file,"larvae",larvae_array, start = c(1, 1, State_vectorized$day$index_day+1),count = c(-1,-1,1))
  
  Data_interpretation$output_nc$output_file=output_file
  return(Data_interpretation)
}

update_function = function(State_vectorized,Data_interpretation){
  
  #day counter
  State_vectorized$day$index_day=State_vectorized$day$index_day+1
  
  #day of the year
  State_vectorized$day$day_year=State_vectorized$day$day_year+1
  
  input_index=State_vectorized$day$day_start_climate+State_vectorized$day$index_day-1

  #loading of next day and sequential parameters update
  State_vectorized$environment$temp_max_now=ncvar_get(Data_interpretation$input_nc$max_temp_nc, "tasmax", start = c(1, 1, input_index), count = c(-1, -1, 1))
  State_vectorized$environment$temp_max_now=  Data_interpretation$data_to_vector$func(State_vectorized$environment$temp_max_now,
                                                                                      Data_interpretation$data_to_vector$elevation_bool,
                                                                                      Data_interpretation$data_to_vector$common_NA_index)
  
  State_vectorized$environment$temp_min_now=  State_vectorized$environment$temp_min_next
  State_vectorized$environment$temp_mean_now=  (State_vectorized$environment$temp_max_now+State_vectorized$environment$temp_min_now)/2
  State_vectorized$environment$temp_max_prev=  State_vectorized$environment$temp_max_now
  State_vectorized$environment$precip_prev=  State_vectorized$environment$precip
  
  State_vectorized$environment$precip=  ncvar_get(Data_interpretation$input_nc$precip_nc, "pr", start = c(1, 1, input_index), count = c(-1, -1, 1))
  State_vectorized$environment$precip=  Data_interpretation$data_to_vector$func(State_vectorized$environment$precip,
                                                                                Data_interpretation$data_to_vector$elevation_bool,
                                                                                Data_interpretation$data_to_vector$common_NA_index)
  
  State_vectorized$environment$temp_min_next=  ncvar_get(Data_interpretation$input_nc$min_temp_nc, "tasmin", start = c(1, 1, input_index+1), count = c(-1, -1, 1))
  State_vectorized$environment$temp_min_next=  Data_interpretation$data_to_vector$func(State_vectorized$environment$temp_min_next,
                                                                                       Data_interpretation$data_to_vector$elevation_bool,
                                                                                       Data_interpretation$data_to_vector$common_NA_index)
  
  #### sun parameters
  State_vectorized$day$sunrise_val=  sunrise_func(Data_interpretation$vector_to_data$refined_lat,
                                                  State_vectorized$day$day_year)
  
  State_vectorized$day$day_length=  daylength(Data_interpretation$vector_to_data$refined_lat,
                                              State_vectorized$day$day_year)
  
  return(State_vectorized)
  
}

# Run the dynamical cpp function
dynamical_run =function(State_vectorized,Data_interpretation){
  
  #daily temp computation
  #we add an additional term (nb_daily_step+1) for the runge-kutta procedure
  #TODO harmonize the time for runge-kutta : the last temperature of the day has to be the first of the next
  temp_array=daily_temp(
    State_vectorized$day$sunrise_val,State_vectorized$environment$temp_max_now,
    State_vectorized$environment$temp_max_prev,
    State_vectorized$environment$temp_min_now,
    State_vectorized$environment$temp_min_next,
    State_vectorized$day$nb_daily_step+1)
  
  mort_diap=1-exp(log(0.017)/84)
  carrying_capacity=5.75+36*State_vectorized$environment$precip_prev
  # print(unlist(lapply(State_vectorized$mosquito_comp,function(x)any(is.na(x)))))
  # print(unlist(lapply(State_vectorized$environment,function(x)any(is.na(x)))))
  # 
  
  carrying_capacity=State_vectorized$environment$carrying_capacity_scale*carrying_capacity
  list_day_step=runge_kutta_simulation(State_vectorized$mosquito_comp$egg, State_vectorized$mosquito_comp$adult_diap,
                                       State_vectorized$mosquito_comp$larvae, 
                                       State_vectorized$mosquito_comp$adult,
                                       temp_array, State_vectorized$environment$precip_prev, State_vectorized$day$day_length,
                                       carrying_capacity, mort_diap, State_vectorized$day$nb_daily_step)
  
  return(list_day_step)
}



#for loop for launching nb_days simulations
run_simulation_for <- function(State_vectorized,Data_interpretation,plot_iteration) {
  start =Sys.time()
  if(nb_days>1){

    for (i in 1:(State_vectorized$day$nb_days-1)){
      
      print(paste("index_day=",State_vectorized$day$day_start+State_vectorized$day$index_day))
      print("Computation and update of daily compartmental values")
      #here i used the order of the compartments which fits the compartments in dynamical run
      #taste of a possible modular framework
      
      #State_vectorized=correction_locarno(State_vectorized)
      
      State_vectorized$mosquito_comp=dynamical_run(State_vectorized,Data_interpretation)
      print("Saving compartmental values and updating variables for next day")
      Data_interpretation=save_function(State_vectorized,Data_interpretation,plot_iteration)
      State_vectorized=update_function(State_vectorized,Data_interpretation)
      print(Sys.time()-start)
      start=Sys.time()
    }
  }
  print(paste("index_day=",State_vectorized$day$day_start+State_vectorized$day$index_day))
  State_vectorized$mosquito_comp=dynamical_run(State_vectorized,Data_interpretation)
  Data_interpretation=save_function(State_vectorized,Data_interpretation,plot_iteration)
  print(Sys.time()-start)
  
  print("Simulation is over, closing netCDF files")
  lapply(Data_interpretation$input_nc,nc_close)
  nc_close(Data_interpretation$output_nc$output_file)
  return(State_vectorized)
}




