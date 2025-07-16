### 2) Analyzing impact of climate change ####
dates <- seq(as.Date(start_date), as.Date(end_date), by = "day")
#saveRDS(R0_raster_04_23, file = "raw/Input_Data/R0_result_current.rds")
R0_per_day_04_23 <- readRDS(file="raw/Input_Data/R0_result_current.rds")
R0_per_day_rcp26 <- readRDS(file="raw/Input_Data/R0_result_RCP26.rds")
R0_per_day_rcp45 <- readRDS(file="raw/Input_Data/R0_result_RCP45.rds")
R0_per_day_rcp85 <- readRDS(file="raw/Input_Data/R0_result_RCP85.rds")

#creating equally distant bins and make the difference of the two last bins created
R0_bins_04_23 <- split_in_equal_bins(R0_per_day_04_23, dates)
diff_raster_04_23 <- diff_sum_r0_last_bins(raster_last_bin = R0_bins_04_23$raster_last_bin,
                                           raster_second_last_bin = R0_bins_04_23$raster_second_last_bin,
                                           dates_of_last_bin = R0_bins_04_23$dates_last_bin, 
                                           dates_of_second_last_bin = R0_bins_04_23$dates_second_last_bin ) #here 2 bins (2004-2013) - (2014-2023)
# plotting the results, 
plot_diff_raster(diff_raster_04_23, title = "Diff of avg number of (R0 ≥ 1) per year in each bin : (2023-2014) vs (2013-2004)")

# comparing the RCP scenarios (2039-2030) with the last bin of current model (2023-2014)
dates_rcp <- seq(as.Date(start_date_rcp), as.Date(end_date_rcp), by = "day")
#computing the diff raster between (2039-2030) vs (2023-2017)
diff_raster_rcp26 <- diff_sum_r0_last_bins(raster_last_bin = R0_per_day_rcp26,
                                           raster_second_last_bin = R0_bins_04_23$raster_last_bin,
                                           dates_of_last_bin = dates_rcp,
                                           dates_of_second_last_bin = R0_bins_04_23$dates_last_bin)
diff_raster_rcp45 <- diff_sum_r0_last_bins(raster_last_bin = R0_per_day_rcp45,
                                           raster_second_last_bin = R0_bins_04_23$raster_last_bin,
                                           dates_of_last_bin = dates_rcp,
                                           dates_of_second_last_bin = R0_bins_04_23$dates_last_bin)
diff_raster_rcp85 <- diff_sum_r0_last_bins(raster_last_bin = R0_per_day_rcp85,
                                           raster_second_last_bin = R0_bins_04_23$raster_last_bin,
                                           dates_of_last_bin = dates_rcp,
                                           dates_of_second_last_bin = R0_bins_04_23$dates_last_bin)
#ATTENTION CHANGER L'ANALYSE DES DATES PAR BINS !!! C'EST FAUX LA PCQ ON CHECK DATES LAST BIN SUR TOUTE LA PéRIODE ET PAS LA BIN ELLE MEME

plot_diff_raster(diff_raster_rcp26, title = "Diff of avg number per year of (R0 ≥ 1)  : RCP26 vs 2023-2017")
plot_diff_raster(diff_raster_rcp45, title = "Diff of avg number per year of (R0 ≥ 1)  : RCP45 vs 2023-2017")
plot_diff_raster(diff_raster_rcp85, title = "Diff of avg number per year of (R0 ≥ 1)  : RCP85 vs 2023-2017")
#plotting by locations
diff_canton <- diff_sum_by_location(cantons_path, diff_raster_04_23)
diff_communes <- diff_sum_by_location(communes_path, diff_raster_04_23)
plot_diff_raster_by_location(diff_canton, title = "Comparing 2004-2013 vs 2014-2023")
plot_diff_raster_by_location(diff_communes, title = "Comparing 2004-2013 vs 2014-2023")


# analyzing per year doing a linear regression
# first, stacking the sum of R0 per year
R0_per_year_04_23 <- sum_r0_per_year(R0_per_day_04_23, dates)
R0_per_year_rcp26 <- sum_r0_per_year(R0_per_day_rcp26, dates_rcp)
R0_per_year_rcp45 <- sum_r0_per_year(R0_per_day_rcp45, dates_rcp)
R0_per_year_rcp85 <- sum_r0_per_year(R0_per_day_rcp85, dates_rcp)
# Doing the linear regression
trend_stats_04_23 <- calculate_trend_stats(R0_per_year_04_23)
trend_stats_rcp26 <- calculate_trend_stats(R0_per_year_rcp26)
trend_stats_rcp45 <- calculate_trend_stats(R0_per_year_rcp45)
trend_stats_rcp85 <- calculate_trend_stats(R0_per_year_rcp85)
# plotting only the slope of linear regression
plot_raster(trend_stats_04_23$slope,
            title = "Trend of number of R0 ≥ 1 per year (2023-2004)")
plot_raster(trend_stats_rcp26$slope, title = "Trend for RCP26")
plot_raster(trend_stats_rcp45$slope, title = "Trend for RCP45")
plot_raster(trend_stats_rcp85$slope, title = "Trend for RCP85")
# plotting the slope for pval < 0.05 
trend_signif_04_23 <- mask(trend_stats_04_23$slope, trend_stats_04_23$pval < 0.05, maskvalue = NA)
plot_raster(trend_signif_04_23,
            title = "Signif trend of number of R0 ≥ 1 per year (2010-2023)")
