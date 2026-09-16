#function to compute the capacity parameter based on 
#previous value, precipitation, and density
#runs from start to end of the ncdf files
capacity_seq=function(capacity,pr_update,dens_update,index_day_update,scale=1e8){
  # Constants
  ALPHA = 0.001
  BETA = 0.00001
  GAMMA = 0.9
  LAMBDA = scale
  
  capacity_next=GAMMA*(1-GAMMA^(index_day_update-1))/(1 - GAMMA^(index_day_update))*capacity
  capacity_next=capacity_next+LAMBDA*(1-GAMMA)/(1 - GAMMA^(index_day_update))*(ALPHA * pr_update + BETA * dens_update)
  return(capacity_next)
}

##### other mosquito compartmental parameters

mosq_mort_j <- function(Temp) {
  Temp <- 0.977 * exp(-0.5 * ((Temp - 21.8) / 16.6)^6)
  Temp <- -log(Temp)
  return(Temp)
}

mosq_mort_e <- function(Temp) {
  Temp <- 0.955 * exp(-0.5 * ((Temp - 18.8) / 21.53)^6)
  Temp <- -log(Temp)
  return(Temp)
}

mosq_mort_a <- function(Temp) {
  #if temperature is negative, power of 0.1 of the temperature is not defined.
  #In Metelmann (2019), they simply ignore it. The mortality rate is anyway already way above one
  return(ifelse (Temp > 0, -log(0.677 * exp(-0.5 * ((Temp - 20.9) / 13.2)^6) * Temp^(1/10)),
                 -log(0.677 * exp(-0.5 * ((Temp - 20.9) / 13.2)^6))))
}

mosq_dia_lay <- function(day_year,day_length,lat) {
  ratio_dia_lay <- 0.5
  CPP <- 10.058 + 0.08965 * lat
  
  return(ifelse(day_length<=CPP & day_year>=183,ratio_dia_lay,0))
}

mosq_dia_hatch <- function(temp_7_prev,day_length_array) {
  CPP <- 11.25
  CTT <- 11.0
  ratio_dia_hatch <- 0.1
  
  return(ifelse(temp_7_prev>=CTT & day_length_array>=CPP,ratio_dia_hatch,0))
}

mosq_water_hatch <- function(pr, dens) {
  e_opt <- 8
  e_var <- 0.05
  e_0 <- 1.5
  e_rat <- 0.2
  e_dens <- 0.01
  e_fac <- 0.01
  
  result <- (1-e_rat) * (1 + e_0) * exp(-e_var * (pr - e_opt)^2) / (exp(-e_var * (pr - e_opt)^2) + e_0) + e_rat * e_dens / (e_dens + exp(-e_fac * dens))
  return(result)
}

mosq_dev_j <- function(Temp) {
  result <- 1/(82.42 - 4.87 * Temp + 0.08 * Temp^2)
  return(result)
}

mosq_dev_i <- function(Temp) {
  result <- 1/(50.1 - 3.574 * Temp + 0.069 * Temp^2)
  return(result)
}

mosq_surv_ed <- function(min_winter) {
  result <- 0.93 * exp(-0.5 * ((min_winter - 11.68) / 15.67) ^ 6)
  return(result)
}

mosq_birth <- function(Temp) {
  return(ifelse(Temp<38.8,33.2 * exp(-0.5 * ((Temp - 70.3) / 14.1)^2) * (38.8 - Temp)^1.5,0))
}
