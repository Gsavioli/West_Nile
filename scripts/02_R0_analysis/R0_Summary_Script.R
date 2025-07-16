### 1) R0 Summary analysis ####
# running the loading data function (take some time to import if big file as input)
data_loaded_04_23 <- load_data(mosquito_path, temp_path, bird_path, mosquito_start_date, start_date, end_date)
data_loaded_rcp26 <- load_data(mosquito_path_rcp26, temp_path_rcp26, bird_path, mosquito_start_date_rcp, start_date_rcp, end_date_rcp)
data_loaded_rcp45 <- load_data(mosquito_path_rcp45, temp_path_rcp45, bird_path, mosquito_start_date_rcp, start_date_rcp, end_date_rcp)
data_loaded_rcp85 <- load_data(mosquito_path_rcp85, temp_path_rcp85, bird_path, mosquito_start_date_rcp, start_date_rcp, end_date_rcp)
# summarize R0 data
# applying Di Pol et a. 2022 formula on basic reproduction number R0
R0_raster_04_23 <- compute_R0_raster(data_loaded_04_23$mosquito, data_loaded_04_23$temperature, data_loaded_04_23$bird)
R0_raster_rcp26 <- compute_R0_raster(data_loaded_rcp26$mosquito, data_loaded_rcp26$temperature, data_loaded_rcp26$bird)
R0_raster_rcp45 <- compute_R0_raster(data_loaded_rcp45$mosquito, data_loaded_rcp45$temperature, data_loaded_rcp45$bird)
R0_raster_rcp85 <- compute_R0_raster(data_loaded_rcp85$mosquito, data_loaded_rcp85$temperature, data_loaded_rcp85$bird)
# Summarize in a list with $result, $sum, $avg
R0_summary_04_23 <- summarise_R0(R0_raster_04_23)
R0_summary_rcp26 <- summarise_R0(R0_raster_rcp26)
R0_summary_rcp45 <- summarise_R0(R0_raster_rcp45)
R0_summary_rcp85 <- summarise_R0(R0_raster_rcp85)
# type = "sum" or "avg" for plotting different plot
plot_summary_R0(R0_summary_04_23, years_range, type = "avg", output_path = paste0(output_dir, "R0_summary_04_23.png"))
plot_summary_R0(R0_summary_rcp26, years_range_rcp, type = "avg", output_path = paste0(output_dir, "R0_summary_rcp26.png"))
plot_summary_R0(R0_summary_rcp45, years_range_rcp, type = "avg", output_path = paste0(output_dir, "R0_summary_rcp45.png"))
plot_summary_R0(R0_summary_rcp85, years_range_rcp, type = "avg", output_path = paste0(output_dir, "R0_summary_rcp85.png"))
# summarize by municipalities : either canton or communes
R0_stats_by_canton_04_23 <- R0_summary_by_location(cantons_path, R0_summary_04_23)
R0_stats_by_commune_04_23 <- R0_summary_by_location(communes_path, R0_summary_04_23)
R0_stats_by_canton_rcp26 <- R0_summary_by_location(cantons_path, R0_summary_rcp26)
R0_stats_by_commune_rcp26 <- R0_summary_by_location(communes_path, R0_summary_rcp26)
R0_stats_by_canton_rcp45 <- R0_summary_by_location(cantons_path, R0_summary_rcp45)
R0_stats_by_commune_rcp45 <- R0_summary_by_location(communes_path, R0_summary_rcp45)
R0_stats_by_canton_rcp85 <- R0_summary_by_location(cantons_path, R0_summary_rcp85)
R0_stats_by_commune_rcp85 <- R0_summary_by_location(communes_path, R0_summary_rcp85)

#plotting for each canton and commune the summary of R0, either sum or avg, here we choose avg
plot_summary_by_location_R0(R0_stats_by_canton_04_23, "2004-2023", "avg", output_path = paste0(output_dir, "R0_summary_by_canton_04_23.png"))
plot_summary_by_location_R0(R0_stats_by_commune_04_23, "2004-2023", "avg", output_path = paste0(output_dir, "R0_summary_by_commune_04_23.png"))
plot_summary_by_location_R0(R0_stats_by_canton_rcp26, "2030-2039", "avg", output_path = paste0(output_dir, "R0_summary_by_canton_rcp26.png"))
plot_summary_by_location_R0(R0_stats_by_commune_rcp26, "2030-2039", "avg", output_path = paste0(output_dir, "R0_summary_by_commune_rcp26.png"))
plot_summary_by_location_R0(R0_stats_by_canton_rcp45, "2030-2039", "avg", output_path = paste0(output_dir, "R0_summary_by_canton_rcp45.png"))
plot_summary_by_location_R0(R0_stats_by_commune_rcp45, "2030-2039", "avg", output_path = paste0(output_dir, "R0_summary_by_commune_rcp45.png"))
plot_summary_by_location_R0(R0_stats_by_canton_rcp85, "2030-2039", "avg", output_path = paste0(output_dir, "R0_summary_by_canton_rcp85.png"))
plot_summary_by_location_R0(R0_stats_by_commune_rcp85, "2030-2039", "avg", output_path = paste0(output_dir, "R0_summary_by_commune_rcp85.png"))
