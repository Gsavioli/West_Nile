#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Script:     R0_Elevation_Script.R
# Author:     Reda Zahri & Giulia Savioli
# Date:       July 2025, revised December 2025
# Description:
#   - Compute and analyze the link between the R0 increase over the 2004-2023 period and the elevation
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# 0) Initialisation----
library(terra)
library(ggplot2)
library(exactextractr)
library(dplyr)
library(rasterVis)
library(RColorBrewer)
library(sf)
library(flextable)
#set working directory to project folder
setwd("C:/Users/gs20v219/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

#source external functions for loading data, computing R0, summarizing and plotting
source("scripts/00_utils/04_R0_Elevation_Function.R")
source("scripts/00_utils/02_R0_Summary_Function.R")

#setting output directory to save results
output_dir <- "output/04_elevation_analysis/"


# 1) Comparing R0 difference to elevation ####

### a) current period inputs (2004-2023)----
#creating the dataframe with R0 diff values, Average days with R0>=1 in 04-23 period (="avg R0 days") and elevation
elevation_raster_path <- "data/processed/elevation/elevation_2km.tif"
diff_raster_path <- "output/03_climate_change_analysis/rasters/diff_raster_04_23.tif"
R0_per_day_path <- "output/02_R0_analysis/rasters/R0_per_day_04_23.tif"

#creating dataframe of elevation value, R0 diff value and avg R0 days in 04-23 period for each pixel within Switzerland
R0_diff_vs_elevation_04_23 <- R0_diff_vs_elevation(diff_raster_path, elevation_raster_path, R0_per_day_path)

#creating a column with ratio of Change in Risk vs avg R0 days in 04-23 period.
R0_diff_vs_elevation_04_23 <- R0_diff_vs_elevation_04_23 %>% 
                                mutate(R0_diff_to_risk_ratio = diff_R0_values / R0_summary_values )

#plot to understand increase in risk relative to avg R0 days 04-23 period
ggplot(R0_diff_vs_elevation_04_23, aes(x = elevation_values, y = R0_diff_to_risk_ratio)) +
  geom_point(alpha = 0.7, size = 2) +
  labs(
    x = "Elevation (m)",
    y = "R0 difference to base risk ratio"
  )

#plotting the plot of R0 diff vs elevation and save
plot_R0_altitude(R0_diff_vs_elevation_04_23,
                 output_path = paste0(output_dir, "plots/R0_diff_vs_elevation_04_23.png"))



#plot the heatmap of R0 diff vs elevation and save
plot_R0_altitude_heatmap(R0_diff_vs_elevation_04_23,
                         x_min = 0, x_max = 2500, x_width = 25,
                         y_min = -15, y_max = 45, y_width = 1,
                         x_tick_divisions=5,
                         y_tick_divisions=12,
                         # title = ""
                         output_path = paste0(output_dir,"plots/R0_diff_vs_elevation_04_23_heatmap.png")
                         )


### b) future period inputs (2030-2039 RCP scenarios)----
rcp_scenarios <- c("RCP26", "RCP45", "RCP85")

#create lists to stacks the results
diff_raster_rcp_path <- list()
R0_diff_vs_elevation_rcp <- list()

#applying a for loop for each rcp scenario
for (rcp in rcp_scenarios) {
  #having the path for the diff rcp raster
  diff_raster_rcp_path[[rcp]] <- paste0("output/03_climate_change_analysis/rasters/diff_raster_", rcp, ".tif")
  
  #creating dataframe of elevation value and R0 diff value for each pixel within Switzerland
  R0_diff_vs_elevation_rcp[[rcp]] <- R0_diff_vs_elevation(diff_raster_path = diff_raster_rcp_path[[rcp]],
                                                          elevation_raster_path = elevation_raster_path,
                                                          R0_per_day_path = R0_per_day_path)
  
  #creating a column with ratio of Change in Risk vs avg R0 days in 04-23 period.
  R0_diff_vs_elevation_rcp[[rcp]] <- R0_diff_vs_elevation_rcp[[rcp]] %>% 
    mutate(R0_diff_to_risk_ratio = diff_R0_values / R0_summary_values )
  
  #plot the simple plot
  plot_R0_altitude(R0_diff_vs_elevation_rcp[[rcp]], 
                   output_path = paste0(output_dir, "plots/R0_diff_vs_elevation_", rcp, ".png"))
  
  #plot the heatmap heatmap of this information and save
  
  plot_R0_altitude_heatmap(R0_diff_vs_elevation_rcp[[rcp]], 
                           x_min = 0, x_max = 2500, x_width = 50,
                           y_min = -100, y_max = 150, y_width = 3.5,
                           x_tick_divisions = 5,
                           y_tick_divisions = 10,
                           # title = "",
                           output_path = paste0(output_dir, "plots/R0_diff_vs_elevation_heatmap_", rcp, ".png")
                           )
}

#plot to understand increase in risk in each rcp scenario relative to avg R0 days 04-23 period
ggplot(R0_diff_vs_elevation_rcp$RCP45 , aes(x = elevation_values, y = R0_diff_to_risk_ratio)) +
  geom_point(alpha = 0.7, size = 2) +
  scale_y_log10() +
  labs(
    title = "Relative Change in Risk, RCP45",
    x = "Elevation (m)",
    y = "R0 difference to base risk ratio"
  )

ggplot(R0_diff_vs_elevation_rcp$RCP26 , aes(x = elevation_values, y = R0_diff_to_risk_ratio)) +
  geom_point(alpha = 0.7, size = 2) +
  scale_y_log10() +
  labs(
    title = "Relative Change in Risk, RCP26",
    x = "Elevation (m)",
    y = "R0 difference to base risk ratio"
  )

ggplot(R0_diff_vs_elevation_rcp$RCP85 , aes(x = elevation_values, y = R0_diff_to_risk_ratio)) +
  geom_point(alpha = 0.7, size = 2) +
  labs(
    title = "Relative Change in Risk, RCP85",
    x = "Elevation (m)",
    y = "R0 difference to base risk ratio"
  )


#2) Elevation threshold----
#above which elevation is the risk always negligible in the 2004-2023 period?

##a) current scenario----

elevation_threshold <- function(df, title){
  # Plot average raster values vs elevation
  p <- ggplot(df, aes(x = elevation_values, y = R0_summary_values)) +
    geom_point(alpha = 0.3, size = 0.5) +
    labs(title = title, x = "Elevation (m)", y = "Average Value") +
    theme_minimal()
  
  print(p)
  
  # Find the maximum elevation at which risk is non-zero:
  # Filter rows where avg_value is greater than zero
  nonzero_rows <- df[df$R0_summary_values > 0, ]
  
  # Find the maximum elevation among these pixels
  max_elev_nonzero <- max(nonzero_rows$elevation_values, na.rm = TRUE)
  print(paste("Max elevation where R0 is non-zero in", title,"=", max_elev_nonzero,"m"))  
}
  
#current 04-23 period
elevation_threshold(R0_diff_vs_elevation_04_23, title= "Current 2004-2023")


##b) future scenario RCP 8.5----

elevation_threshold_rcp <- function(R0_per_day_path, title){
  
  #load elevation data:
  elevation_raster <- rast("data/processed/elevation/elevation_2km.tif")
  # Extract elevation values
  elev_vals <- values(elevation_raster)
  
  #get R0 data for rcp scenario
  R0_raster <- rast(R0_per_day_path)
  R0_summary <- summarise_R0(R0_raster)
  names(R0_summary$avg) <- "avg" #to avoid confusion, ensure the avg values are named avg.
  
  # Extract pixel values from average raster
  avg_vals <- values(R0_summary$avg)
  
  # Combine into one data frame
  df <- data.frame(elevation = elev_vals, avg_value = avg_vals)
  
  # Remove NAs
  df <- na.omit(df)
  
  # Plot average raster values vs elevation
  p_rcp <- ggplot(df, aes(x = DHM200, y = avg)) +
    geom_point(alpha = 0.3, size = 0.5) +
    labs(title = title, x = "Elevation (m)", y = "Average annual risk days") +
    theme_minimal()
  
  print(p_rcp)
  
  # Find the maximum elevation at which risk is non-zero:
  #Filter rows where avg_value is greater than zero
  nonzero_rows <- df[df$avg > 0, ]
  
  # Find the maximum elevation among these pixels
  max_elev_nonzero <- max(nonzero_rows$DHM200, na.rm = TRUE)
  
  print(paste("Max elevation where R0 is non-zero in", title,"=", max_elev_nonzero,"m"))  
  
}

elevation_threshold_rcp(R0_per_day_path = "output/02_R0_analysis/rasters/R0_per_day_RCP26.tif",
                        title = "RCP 2.6")
elevation_threshold_rcp(R0_per_day_path = "output/02_R0_analysis/rasters/R0_per_day_RCP45.tif",
                        title = "RCP 4.5")
elevation_threshold_rcp(R0_per_day_path = "output/02_R0_analysis/rasters/R0_per_day_RCP85.tif",
                        title = "RCP 8.5")

#3) Summary and correlation by elevation ----

##a) summary table----
summary_df <- R0_diff_vs_elevation_04_23 %>%
  mutate(elevation_bin = cut_width(elevation_values, width = 250, boundary = 0, dig.lab = 5)) %>%
  group_by(elevation_bin) %>%
  summarise(
    mean = mean(R0_summary_values, na.rm = TRUE),
    median = median(R0_summary_values, na.rm = TRUE),
    max = max(R0_summary_values, na.rm = TRUE),
    min = min(R0_summary_values, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

summary_df

ft <- flextable(summary_df) %>%
  set_header_labels(
    elevation_bin = "Elevation (m)",
    mean = "Mean", median = "Median",
    max = "Max", min = "Min", n = "N"
  ) %>%
  colformat_double(j = c("mean", "median", "max", "min"), digits = 2) %>%
  autofit()

ft
save_as_docx(ft, path = "output/04_elevation_analysis/tables/R0_elevation_summary.docx")


##b) boxplot----

summary_boxplot <- R0_diff_vs_elevation_04_23 %>%
  mutate(
    elevation_bin = cut(
      elevation_values,
      breaks = c(seq(0, 1750, by = 250), Inf),
      right = FALSE,
      labels = c(
        paste0(seq(0, 1500, by = 250), "-", seq(250, 1750, by = 250)),
        "1750+"
      )
    )
  ) %>%
  ggplot(aes(x = elevation_bin, y = R0_summary_values)) +
  geom_boxplot(fill = "firebrick", alpha = 0.2, coef = NULL) +
  theme_bw() +
  xlab("Elevation (m a.s.l.)") +
  ylab(expression(paste("Mean Days per Year with R"[0] >= 1))) +
  theme(
    axis.title.x = element_text(size = 10),
    axis.title.y = element_text(size = 10),
    axis.text.x  = element_text(size = 8, angle = 45, hjust = 1),
    axis.text.y  = element_text(size = 8),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )


summary_boxplot

ggsave(
  filename = "output/04_elevation_analysis/plots/summary_boxplot.png",
  plot = summary_boxplot,
  width = 1200,
  height = 900,     # pick a height that keeps a sensible aspect ratio
  units = "px",
  dpi = 300,
  bg = "white"
)



