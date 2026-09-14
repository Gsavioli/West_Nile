#BACKGROUND---------------------------------------------------------------------
# Script:     R0_Climate_Change_Script.R
# Author:     Giulia Savioli
# Date:       July 2026
# Description:
#   - assessing the difference in average daily temperature and adult mosquito
# abundance and the altitude of municipalities with negative difference (i.e.
# reduction) in risk between 2024-2023 and the future climate scenarios.
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<

#0. Initialisation----
library(terra)
library(ggplot2)
library(exactextractr)
library(dplyr)
library(rasterVis)
library(RColorBrewer)
library(sf)
library(lubridate)
library(tidyterra)
library(paletteer)
library(patchwork)

#set working directory to project folder
setwd("C:/Users/gs20v219/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

#setting output directory to save results
output_dir <- "output/03_climate_change_analysis/"

#1. Import data----
communes_path <- "data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_HOHEITSGEBIET.shp"
neg_communes <- st_read("output/03_climate_change_analysis/shapefiles/negative_R0_difference_communes.shp")$NAME
temp_current <- rast("data/processed/temperature/temperature_2004_2023.nc")
temp_future <- rast("data/processed/temperature/CH2018_2030_2040_avgr_RCP85.nc")
mosquito_current <- rast("data/processed/mosquito/mosquito_adults_2004_2023.nc")
mosquito_future <- rast("data/processed/mosquito/mosquito_adults_2030_2039_RCP85.nc")
elev <- rast("data/processed/elevation/elevation_2km.tif")

#2. Date restriction to 2014-2023----
#the *current" data runs from 2004 to 2023, but we are only interested in 2014-2023

date_restrict <- function(raster, start_date, end_date){
  
  start_date <- as.Date("2014-01-01")
  end_date <- as.Date("2023-12-31")
  times <- as.Date(time(raster))
  raster_restricted <- raster[[times >= start_date & times <= end_date]]
}

temp_current <- date_restrict(temp_current) #restrict to 2014-2023
mosquito_current <- date_restrict(mosquito_current) #restrict to 2014-2023

# 3. Calculate average daily values----
# Calculate average values for temperature and mosquitoes per day, month and year

avg_daily <- function(raster) {
  # Extract day of year (1 to 366)
  times <- as.Date (time(raster))
  day_of_year <- as.numeric(format(times, "%j"))
  
  # Calculate mean temperature for each day of year (grouping layers by day_of_year)
  avg_daily <- tapp(raster, day_of_year, mean, na.rm=TRUE)
  names(avg_daily) <- paste0("day_", 1:nlyr(avg_daily))
  
  #remove 29th of feb (day 60), to easily compare to other rasters
  avg_daily <- avg_daily[[-60]]
  
  #assign dates as time, using any non-leap year as a template
  dates <- ymd("2001-01-01") + days(0:364)
  time(avg_daily) <- dates
  
  # Return the results as a list
  daily_avg = avg_daily
  
}

current_avg_daily_temp <- avg_daily(temp_current)
current_avg_daily_mosq <- avg_daily(mosquito_current)                          
future_avg_daily_mosq <- avg_daily(mosquito_future)

#temp_future already exist as daily average temp values. We only need to 
#assign dates, as there is no 'time' attributes at the moment
dates <- ymd("2001-01-01") + days(0:364)
time(temp_future) <- dates
future_avg_daily_temp <- temp_future

#remove unused rasters and clean up your memory

rm(temp_current, temp_future, mosquito_current, mosquito_future)
gc()  

#4. Calculate differences - future vs current ----

diff_temp = future_avg_daily_temp - current_avg_daily_temp
diff_mosq = future_avg_daily_mosq - current_avg_daily_mosq  

#Calculate average daily difference per month

diff_temp_avg_mth <- tapp(diff_temp, "month", fun = mean)
diff_mosq_avg_mth <- tapp(diff_mosq, "month", fun = mean)

#5. Summarise by commune----

diff_by_commune_layers <- function(communes_path, diff_raster){
  
  #importing the canton SHP file from SwissTopo
  #Converting the correct projection coordinates for cantons (manually)
  communes <- st_read(communes_path) %>%
    st_make_valid() %>%
    st_transform(crs = "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0") #creating manually the crs EPSG:2056 CRS
  communes_vect <- vect(communes)
  
  #Extract value for each commune
  diff_commune <- terra::extract(diff_raster, communes_vect, fun = mean, na.rm = T)
  
  # Remove ID column
  diff_values <- diff_commune[, -1]
  
  # Rename columns depending on number of layers
  if (nlyr(diff_raster) == 1) {
    names(diff_values) <- "layer_1"
  } else {
    names(diff_values) <- paste0("M_", seq_len(nlyr(diff_raster)))
  }
  
  # Bind extracted values to sf object
  diff_commune_shp <- bind_cols(communes, diff_values)
  
  return(diff_commune_shp)
  
}

diff_temp_avg_mth_communes <- diff_by_commune_layers(communes_path, diff_temp_avg_mth)
diff_mosq_avg_mth_communes <- diff_by_commune_layers(communes_path, diff_mosq_avg_mth)

#6. Plot difference by commune----

plot_diff_by_commune_layers <- function(diff_commune_shp, layer_name, fill, title) {
  
  plot_diff_commune <- ggplot(diff_commune_shp) +
    geom_sf(aes_string(fill = layer_name)) + 
    scale_fill_gradient2(
      name = fill,
      low = "blue", mid = "white", high = "red", midpoint = 0,
      na.value = "grey",
      guide = guide_colorbar(barwidth = 2, barheight = 8)
    ) +
    theme_minimal() +
    labs(fill = fill) +
    ggtitle(title)
  
  return(plot_diff_commune)
}

#apply this plot function in a loop, to each month (layer)

plot_diff_by_months <- function(diff_commune_shp, n_months = 12, col_prefix = "M_", 
                                title_prefix = "Monthly Difference - Month", temp_or_mosq,
                                plot_func) {
 
  plots_list <- vector("list", n_months)
  
  for (i in seq_len(n_months)) {
    layer_col <- paste0(col_prefix, i)
    plot_title <- paste(title_prefix, i)
    plots_list[[i]] <- plot_func(diff_commune_shp, layer_col, fill = paste0("Average Daily", temp_or_mosq, "Difference-"), title = plot_title)
  }
  
  return(plots_list)
}


## Plot - Average daily temperature difference per month, all communes----
plots_list_temp_diff_avg_mnth <- plot_diff_by_months(
  diff_commune_shp = diff_temp_avg_mth_communes,
  temp_or_mosq = "Temperature",
  plot_func = plot_diff_by_commune_layers
)

print(plots_list_temp_diff_avg_mnth[[6]])
# arrange plots using patchwork package, if you want 
#plot_mnth_temp_diff_avg <- wrap_plots(plots_list_temp_diff_avg_mnth)


## Plot - Average daily mosquito difference per month, all communes----

plots_list_mosq_diff_avg_mnth <- plot_diff_by_months(
  diff_commune_shp = diff_mosq_avg_mth_communes,
  temp_or_mosq = "Mosquito",
  plot_func = plot_diff_by_commune_layers
)

print(plots_list_mosq_diff_avg_mnth[[6]])
# arrange plots using patchwork package if you want
#wrap_plots(plots_list_mosq_diff_avg_mnth)

#7. Join temperature and mosquito differences----

# Select relevant columns
cols_to_keep <- c("KANTONSNUM", "NAME", paste0("M_", 1:12), "geometry")

temp_diff_join <-diff_temp_avg_mth_communes %>% select(all_of(cols_to_keep))
mosq_diff_join <- diff_mosq_avg_mth_communes %>% select(all_of(cols_to_keep))

# Rename monthly fields
temp_diff_join <- temp_diff_join %>%
  rename_with(~ paste0("temp_diff_", .), .cols = paste0("M_", 1:12))

mosq_diff_join <- mosq_diff_join %>%
  rename_with(~ paste0("mosq_diff_", .), .cols = paste0("M_", 1:12))

# Join on unique identifier (e.g., KANTONSNUM)
# Remove geometry from one before joining to avoid duplication.
mosq_diff_join <- mosq_diff_join %>%
  st_set_geometry(NULL)  # remove geometry for join

joined_diffs_sf <- temp_diff_join %>%
  left_join(mosq_diff_join, by = c("KANTONSNUM", "NAME"))

# Joined_diffs_sf'is an sf object containing geometry and all desired renamed columns of temp_diff and mosq_diff for each month 


#isolate only the communes with negative R0 differences
joined_diffs_neg_communes <- joined_diffs_sf %>%
  filter(NAME %in% neg_communes)

# Gather temp_diff and mosq_diff columns separately
temp_cols <- paste0("temp_diff_M_", 1:12)
mosq_cols <- paste0("mosq_diff_M_", 1:12)

# Summarise mean per commune for temp_diff and mosq_diff
diff_summary_df <- joined_diffs_neg_communes %>%
  st_drop_geometry() %>%
  select(NAME, all_of(temp_cols), all_of(mosq_cols)) %>%
  rowwise() %>%
  mutate(mean_temp_diff = mean(c_across(all_of(temp_cols)), na.rm = TRUE),
         mean_mosq_diff = mean(c_across(all_of(mosq_cols)), na.rm = TRUE)) %>%
  ungroup()

# Plot bar plot of means for:

#temp_diff
summary_long_temp <- diff_summary_df %>%
  select(NAME, mean_temp_diff) %>%
  pivot_longer(cols = mean_temp_diff,
               names_to = "Type",
               values_to = "MeanDiff")

temp_diff_commune_plot <-
  ggplot(summary_long_temp, aes(x = reorder(NAME, MeanDiff), y = MeanDiff, fill = Type)) +
  geom_col(position = "dodge") +
  
  geom_text(
    aes(label = round(MeanDiff,1)),
    position = position_dodge(0.9),
    hjust = 1.1,
    size = 3
  )+
  
  coord_flip() +
  
  scale_y_continuous(limits = c(-3, 0)) +
  
  labs(y = "Mean Daily Temperature Difference (°C)",
       x = "Municipality") +
  theme(legend.position = "none")


#mosq_diff
summary_long_mosq <- diff_summary_df %>%
  select(NAME, mean_mosq_diff) %>%
  pivot_longer(cols = mean_mosq_diff,
               names_to = "Type",
               values_to = "MeanDiff")

#exclude Morcote from the plot for readability, due to extremey high value for mosquitoes (Almost 6,000,000)
summary_long_mosq <- summary_long_mosq %>%
  filter(NAME != "Morcote")

mosq_diff_commune_plot <- 
  ggplot(summary_long_mosq, aes(x = reorder(NAME, MeanDiff), y = MeanDiff, fill = Type)) +
  geom_col(position = position_dodge(0.9)) +
  geom_text(
    aes(label = round(MeanDiff,1)),
    position = position_dodge(0.9),
    hjust = 1.1,
    size = 3
  )+
  coord_flip() +
  
  scale_y_continuous(limits = c(-2800, 100)) +
  
  labs(y = "Mean Daily Mosquito Difference\n (number of adult female mosquitoes)",
       x = "Municipality",
       caption = "Note: Municipality Morcote excluded from plot (value ≈ 5,652,280) for readability.")+
  theme(legend.position = "none")


temp_diff_commune_plot + mosq_diff_commune_plot


#save plots

ggsave(filename = "neg_communes_temp_diff.png", plot = temp_diff_commune_plot, 
       path = paste0(output_dir, "/plots"),    # your output directory path here
       width = 8, height = 6, units = "in", dpi = 300)

ggsave(filename = "neg_communes_mosq_diff.png", plot = mosq_diff_commune_plot, 
       path = paste0(output_dir, "/plots"),    # your output directory path here
       width = 8, height = 6, units = "in", dpi = 300)



#8. Elevation analysis----

#importing the canton SHP file from SwissTopo
#Converting the correct projection coordinates for cantons (manually)
communes <- st_read(communes_path) %>%
  st_make_valid() %>%
  st_transform(crs = "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0") #creating manually the crs EPSG:2056 CRS
communes_vect <- vect(communes)

#Extract value for each commune
elev_commune <- terra::extract(elev, communes_vect, fun = mean, na.rm = T)

#Join it to the name of the commune
elev_commune_shp <- communes %>%
  dplyr::mutate(
    elev = elev_commune[, 2]   # 2nd column = extracted value
  )

names(elev_commune_shp)

elev_commune_shp <- elev_commune_shp %>% select(c("KANTONSNUM", "NAME", "elev"))

elev_df <- data.frame(
  kanton = elev_commune_shp$KANTONSNUM,
  name = elev_commune_shp$NAME,
  elevation = elev_commune_shp$elev)

elev_neg_communes <- elev_df %>%
  filter(name %in% neg_communes)

elev_neg_communes_plot <-
  ggplot(elev_neg_communes, aes(x = name, y = elevation)) +
  geom_col() +                       # bar chart with heights = elevation
  
  scale_x_discrete(labels = function(x) #use this to split the longer municipality names over two lines (looks better on plot)
    gsub("Comunanza Cadenazzo/Monteceneri",
         "Comunanza Cadenazzo/\nMonteceneri",
         x)
  ) +
  
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +   # rotate labels
  labs(x = "Municipality", y = "Elevation (m)")

#save plot:

ggsave(filename = "neg_communes_elevations.png", plot = elev_neg_communes_plot, 
       path = paste0(output_dir, "/plots"),    # your output directory path here
       width = 8, height = 6, units = "in", dpi = 300)


