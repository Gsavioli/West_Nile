#Information----

#Title: "Script3-R0 Risk map"
#Author: Reda Zahri, Giulia Savioli & Lilian Goepp 
#Date: May 2025

##Goals----
# Create a raster with the values of R0 per pixel per day, as a start of many other analysis
# To create a risk map of cantons for West Nile Virus, based on R0
# table summary (as csv) with these risk values per commune/gemeinde
# Everything should be written as function, to make it more reproducible

##Data Sources----
#equations for R0 and temperature dependent variable from Di Pol et al. 2022

#rm(list = ls())
#gc()

#Install packages----
#install.packages("terra")
#install.packages("ggplot2")
#install.packages("future")
#install.packages("lubridate")
#install.packages("sf")
#install.packages("magick")
#install.packages("exactextractor")
#install.packages("dplyr")

library(terra)
library(ggplot2)
library(future)
library(lubridate)
library(sf)
library(magick)
library(exactextractr)
library(dplyr)

#setting the working directory with all necessary files to import
#setwd("~/Uni/Master/Fourth Semester/Master Thesis/Code/Data")


### LOADING THE DATA ####
load_data <- function(mosquito_path, temperature_path, bird_path, mosquito_start_date, start_date, end_date) {
  
  #Load all the necessary data for R0 calculation
  #Mosquito/Temperature/Bird path must be written as local path of the computer between ''
  #Start_date & End_date must be written as 'YYYY-MM-DD'
  #The first layer of Mosquito (day 1 of mosquito demographics) must correspond to the mosquito_start_date e.g "2000-01-01"
  #Make sure also every raster have the same projection system and are thus pixel aligned
  
  #importing the corresponding raster
  mosquito <- rast(mosquito_path)
  bird <- rast(bird_path)
  temperature <- readRDS(temperature_path)
  
  mosquito_adults<-mosquito[[which(grepl("adult",names(mosquito))&!grepl("diap",names(mosquito)))]]
  
  start_date <- as.Date(start_date) 
  end_date <- as.Date(end_date)
  mosquito_start_date <- as.Date(mosquito_start_date)
  
  all_dates <- seq(mosquito_start_date, by = "day", length.out = nlyr(mosquito_adults))
  target_indices <- which(all_dates >= start_date & all_dates <= end_date)
  
  mosquito_adults_selected <- mosquito_adults[[target_indices]]
  
  return(list(mosquito = mosquito_adults_selected, temperature = temperature, bird = bird))
}

#trying the load_data function
#mosquito_path <- "raw/mosquito/culex_2000_2023_modified_larvae_threshold0999.nc"
#bird_path <- "Outputs/Rasters/harmonised_bird.tif"
#temp_path <- "raw/climate/current_model/temperature_2010_2023.nc" 
#mosquito_start_date <- "2000-01-01"
#start_date <- "2010-01-01"
#end_date <- "2023-12-31"

#data_loaded <- load_data(mosquito_path, temp_path, bird_path, mosquito_start_date, start_date, end_date)


### CALCULATING R0_Psi, R0_raster & Summary_R0 ####
calc_R0_psi <- function(x, pb, rb){
  #create a vector called result, filled with NaN, with same length as x
  result <- rep(NA, length(x))
  #create an object "valid" for all non-NaN or NA values
  valid <- !is.na(x) & !is.nan(x)
  
  #calcualte your temperature dependent variables base on the following
  #equations (the euqations and variables come from Di Pol et al 2022)
  
  #Quadratic: f(T) = -q(T-Tmin)(T-Tmax) - used for at and EIPt
  #Linear: f(T) = -qT + c - used for 1/mt
  #Brière: f(T) = qT(T-Tmin)*sqrt(Tmax-T) - used for bt, ct.
  #T is temperature data from temp_raster
  at <- pmax(-6.74e-5 * (x - 8.72) * (x - 250.6), 0)
  bct <- pmax(1.03e-3 * x * (x - 14.02) * sqrt(pmax(34.76 - x, 0)), 0)
  mt <- pmax(1 / (-5.24 * x + 178.32), 0)
  EIPt <- pmax(-0.14 * (x - 5.43) * (x - 34.36), 0)
  
  result <- sqrt((at^2 * pb * bct * exp(-mt * EIPt)) / (rb * mt))
  result[!valid] <- NA
  
  return(result)
}

compute_R0_raster <- function(mosquito_adults, temp_raster, bird_raster, pb = 0.81, rb = 0.19, cores = 16) {
  #R0 = sqrt((at^2*pb*bct*exp(-mt*EIPt)*M)/(rb*B*mt))   (from Di Pol et al 20222)
  
  #to speed up the script, the equation is separate into two parts, first we do
  #sqrt(M/B), and the rest we call R0_psi. R0 is the product of these two.
  invB <- ifel(bird_raster < 1, 0, 1 / bird_raster)
  ##sqrt(M/B)----
  #calculate sqrt(M/B), to be used in R0 equation; first, deal with negative bird values, and also values <1
  MB_ratio <- sqrt(mosquito_adults * invB)
  
  ##R0-psi----
  # Set up parallel processing
  terraOptions(memfrac = 0.8, verbose = TRUE)
  # Process the raster
  R0_psi <- app(temp_raster, fun = calc_R0_psi, cores = cores, pb = pb, rb = rb)
  # Finish calculating R0
  R0_result_raster <- R0_psi * MB_ratio
  # reset to sequential (stops any remanining parallel workers)
  plan(sequential)
  
  return(R0_result_raster)
}

summarise_R0 <- function(R0_raster, threshold = 1) {
  #Make it binary
  binary_R0 <- ifel(R0_raster >= threshold, 1, 0)
  #sum raster for all the days in your data
  sum_raster <- sum(binary_R0, na.rm = TRUE)
  #average the sum of R0 with the total amount of years we have -> avg of the number of R0/day
  avg_per_year <- sum_raster / round((nlyr(R0_raster) / 365))
  
  return(list(result = R0_raster, sum = sum_raster, avg = avg_per_year))
}

plot_summary_R0 <- function(R0_summary, years_range, 
                            type = c("sum", "avg"), 
                            threshold = 1, 
                            output_path = NULL) {
  type <- match.arg(type)
  
  # Sélectionner la couche et définir le titre
  if (type == "sum") {
    raster_to_plot <- R0_summary$sum
    plot_title <- paste0("Number of days for which R0 ≥ ", threshold, ", years ", years_range)
  } else if (type == "avg") {
    raster_to_plot <- R0_summary$avg
    plot_title <- paste0("Average number of days per year for which R0 ≥ ", threshold, ", years ", years_range)
  }
  
  # Créer le plot
  if (!is.null(output_path)) {
    png(output_path, width = 1200, height = 1000)
    plot(raster_to_plot, main = plot_title)
    dev.off()
    message("Plot saved to: ", output_path)
  } else {
    plot(raster_to_plot, main = plot_title)
  }
}

#trying to summarise R0 raster
#R0_raster <- compute_R0_raster(data_loaded_10_23$mosquito, data_loaded_10_23$temperature, data_loaded_10_23$bird)
#R0_summary <- summarise_R0(R0_raster)

### Summarize per location : canton/commune
R0_summary_by_location <- function(location_path, R0_summary){
  #importing the sum and average from summarise_R0 function
  R0_sum <- R0_summary$sum
  R0_avg <- R0_summary$avg
  #importing the canton SHP file from SwissTopo
  #Converting the correct projection coordinates for cantons (manually)
  locations <- st_read(location_path) %>%
    st_make_valid() %>%
    st_transform(crs = "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0") #creating manually the crs EPSG:2056 CRS
  locations_vect <- vect(locations)
  
  #Extract for each canton, extracting mean to compare the canton appropriately between themselves
  #sum
  R0_sum_by_location <- extract(R0_sum, locations_vect, fun = mean, na.rm = T)
  #avg
  R0_avg_by_location <- extract(R0_avg, locations_vect, fun = mean, na.rm = T)
  
  #Join it to the name of the canton
  R0_stats <- locations %>%
    dplyr::mutate(
      R0_sum = R0_sum_by_location[, 2],   # 2e colonne = valeur extraite
      R0_avg = R0_avg_by_location[, 2]
    )
  
  return(R0_stats)
}


#plotting the results per location
plot_summary_by_location_R0 <- function(R0_stats, years_range, 
                            type = c("sum", "avg"), 
                            threshold = 1, 
                            output_path = NULL) {
  #for type, either choose "sum" or "avg" when running the function
  type <- match.arg(type)
  
  # Sélectionner la couche et définir le titre
  if (type == "sum") {
    plot_title <- paste0("Number of days for which R0 ≥ ", threshold, " per location, years ", years_range)
    #and plotting depending on the type of plot we want : either sum or avg
    if (!is.null(output_path)) {
      png(output_path, width = 1200, height = 1000)
      print(
        ggplot(R0_stats) +
          geom_sf(aes(fill = R0_sum)) +
          scale_fill_viridis_c() +
          labs(title = plot_title, fill = "Total") +
          theme_minimal()
      )
      dev.off()
      message("Plot saved to: ", output_path)
    } else {
      ggplot(R0_stats) +
        geom_sf(aes(fill = R0_sum)) +
        scale_fill_viridis_c() +
        labs(title = plot_title, fill = "Total") +
        theme_minimal()
    }
  } else if (type == "avg") {
    plot_title <- paste0("Mean annual number of days for which R0 ≥ ", threshold, " per location, years ", years_range)
    if (!is.null(output_path)) {
      png(output_path, width = 1200, height = 1000)
      print(
        ggplot(R0_stats) +
          geom_sf(aes(fill = R0_avg)) +
          scale_fill_viridis_c() +
          labs(title = plot_title, fill = "Mean") +
          theme_minimal()
      )
      dev.off()
      message("Plot saved to: ", output_path)
    } else {
      ggplot(R0_stats) +
        geom_sf(aes(fill = R0_avg)) +
        scale_fill_viridis_c() +
        labs(title = plot_title, fill = "Mean") +
        theme_minimal()
    }
  }
}

