### 3) Comparing the increase of R0 vs the elevation ####
#creating the dataframe having R0 diff values and the elevation
elevation_raster_path <- "raw/elevation/DHM200.asc"

R0_diff_vs_elevation_04_23 <- R0_diff_vs_elevation(diff_raster = diff_raster_04_23, elevation_raster_path)
R0_diff_vs_elevation_rcp26 <- R0_diff_vs_elevation(diff_raster_rcp26, elevation_raster_path)
R0_diff_vs_elevation_rcp45 <- R0_diff_vs_elevation(diff_raster_rcp45, elevation_raster_path)
R0_diff_vs_elevation_rcp85 <- R0_diff_vs_elevation(diff_raster_rcp85, elevation_raster_path)
#plotting the plot of R0 diff vs elevation
plot_R0_altitude(R0_diff_vs_elevation_04_23$dataframe, title = "Avg number of days where R0 ≥ 1 difference (2023-2017) - (2017-2010) \nvs Altitude (m)")
plot_R0_altitude(R0_diff_vs_elevation_rcp26$dataframe, title = "R0 diff (RCP 26) vs altitude")
plot_R0_altitude(R0_diff_vs_elevation_rcp45$dataframe, title = "R0 diff (RCP 45) vs altitude")
plot_R0_altitude(R0_diff_vs_elevation_rcp85$dataframe, title = "R0 diff (RCP 85) vs altitude")
