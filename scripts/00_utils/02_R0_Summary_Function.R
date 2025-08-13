# ------------------------------------------------------------------------------
# Script:     R0 Risk Map Functions
# Authors:    Reda Zahri, Giulia Savioli, Lilian Goepp
# Date:       May 2025
# Description:
#   - Computes the basic reproduction number (R0) for WNV at pixel level
#   - Aggregates results to summary risk maps by geographic location (commune/canton)
#   - Designed for reproducible analysis using modular functions
# ------------------------------------------------------------------------------


##Data Sources
#equations for R0 and temperature dependent variables from Di Pol et al. 2022

### LOADING THE DATA ####
load_data <- function(mosquito_path, temperature_path, bird_path) {
  
  #Load all the necessary data for R0 calculation
  #Mosquito/Temperature/Bird path must be written as local path of the computer between ''
  
  #importing the corresponding raster
  mosquito <- rast(mosquito_path)
  bird <- rast(bird_path)
  temperature <- rast(temperature_path)
  
  return(list(mosquito = mosquito, temperature = temperature, bird = bird))
}

### CALCULATING R0_Psi, R0_raster & Summary_R0 ####
calc_R0_psi <- function(x, pb, rb){
  #create a vector called result, filled with NaN, with same length as x
  result <- rep(NA, length(x))
  #create an object "valid" for all non-NaN or NA values
  valid <- !is.na(x) & !is.nan(x)
  
  #calculate your temperature dependent variables based on the following
  #equations (the equations and variables come from Di Pol et al 2022)
  
  #Quadratic: f(T) = -q(T-Tmin)(T-Tmax) - used for at and EIPt
  #Linear: f(T) = -qT + c - used for 1/mt
  #Brière: f(T) = qT(T-Tmin)*sqrt(Tmax-T) - used for bt, ct.
  #where T is temperature data from temp_raster
  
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
  
  #to speed up the script, the equation is separated into two parts, first we do
  #sqrt(M/B), and the rest we call R0_psi. R0 is the product of these two.

  ##sqrt(M/B)----
  #calculate sqrt(M/B), to be used in R0 equation; first, deal with negative bird values, and also values <1
  invB <- ifel(bird_raster < 1, 0, 1 / bird_raster)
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
  #average the sum of R0 with the total amount of years we have -> avg of the number of days where R0>=1 per year
  avg_per_year <- sum_raster / round((nlyr(R0_raster) / 365))
  
  return(list(result = R0_raster, sum = sum_raster, avg = avg_per_year))
}

plot_summary_R0 <- function(R0_summary, years_range, 
                            type = c("sum", "avg"), 
                            threshold = 1, 
                            output_path = NULL) {
  type <- match.arg(type)
  
<<<<<<< Updated upstream
<<<<<<< Updated upstream
<<<<<<< Updated upstream
<<<<<<< Updated upstream
  #Select the type of plot and set the title accordingly
  if (type == "sum") {
    raster_to_plot <- R0_summary$sum
    plot_title <- paste0("Number of days for which R0 ≥ ", threshold, ", years ", years_range)
  } else if (type == "avg") {
    raster_to_plot <- R0_summary$avg
    plot_title <- paste0("Average number of days per year for which R0 ≥ ", threshold, ", years ", years_range)
  }
  
  #create the plot
=======
=======
>>>>>>> Stashed changes
=======
>>>>>>> Stashed changes
=======
>>>>>>> Stashed changes
  # select the raster to be displayed
  raster_to_plot <- if (type == "sum") R0_summary$sum else R0_summary$avg
  
  # Define the breaks and the viridis palette
  breaks <- seq(0, 180, length.out = 100)
  viridis_cols <- viridis::viridis(length(breaks) - 1)
  
  plt <- rasterVis::levelplot(
    raster_to_plot,
    margin = FALSE,
    main = list(label = plot_title, cex = 2),
    col.regions = viridis_cols,
    at = breaks,
    colorkey = list(
      labels = list(cex = 1),
      width = 1.5,
      height = 1
    )
  )
  
  # Save plot or display
<<<<<<< Updated upstream
<<<<<<< Updated upstream
<<<<<<< Updated upstream
>>>>>>> Stashed changes
=======
>>>>>>> Stashed changes
=======
>>>>>>> Stashed changes
=======
>>>>>>> Stashed changes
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
      R0_sum = R0_sum_by_location[, 2],   # 2nd column = extracted value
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
  
<<<<<<< Updated upstream
<<<<<<< Updated upstream
<<<<<<< Updated upstream
<<<<<<< Updated upstream
  #Select the type of plot and set the title accordingly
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
=======
=======
>>>>>>> Stashed changes
=======
>>>>>>> Stashed changes
=======
>>>>>>> Stashed changes
  # Choose the variable to represent
  fill_var <- if (type == "sum") "R0_sum" else "R0_avg"
  fill_label <- if (type == "sum") "Total" else "Mean"
  
  p <- ggplot(R0_stats) +
    geom_sf(aes_string(fill = fill_var)) +
    scale_fill_viridis_c(
      option = "viridis",  # or "magma", "plasma", etc.
      limits = c(0, 180),  
      na.value = "grey90"
    ) +
    labs(title = plot_title, fill = fill_label) +
    theme_minimal()
  
  # Save plot or display
  if (!is.null(output_path)) {
    png(output_path, width = 1200, height = 1000, res = 200)
    print(p)
    dev.off()
    message("Plot saved to: ", output_path)
  } else {
    print(p)
>>>>>>> Stashed changes
  }
}


### STILL TO DO IF NECESSARY !!! ###
#summary (as csv) with these risk values per commune/gemeinde. Also to create
#an animation of the the risk evolution per month.