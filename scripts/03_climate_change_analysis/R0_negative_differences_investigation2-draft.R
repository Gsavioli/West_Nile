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

#set working directory to project folder
setwd("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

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

#2. "Current" - date restriction to 2014-2023----

date_restrict <- function(raster, start_date, end_date){
  start_date <- as.Date("2014-01-01")
  end_date <- as.Date("2023-12-31")
  times <- as.Date(time(raster))
  raster_restricted <- raster[[times >= start_date & times <= end_date]]
}

loc_restrict <- function(raster, commune_name){
  communes <- st_read(communes_path) %>%
  st_make_valid() %>%
  st_transform(crs = "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0") #creating manually the crs EPSG:2056 CRS
  
  communes_vect <- vect(communes)
  communes_vect <- filter(communes_vect, NAME== commune_name)
}

filtered_raster <- loc_restrict(temp_current, 'Matten bei Interlaken')
plot(filtered_raster)


current_temp_14_23 <- date_restrict(temp_current)
current_mosq_14_23 <- date_restrict(mosquito_current)  

# 3. Calculate average values----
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
  
  # Calculate mean for whole year (all layers)
  avg_year <- app(avg_daily, mean, na.rm = TRUE)
  
  # Calculate mean for each month (group layers by month)
  months <- month(dates)
  avg_month <- tapp(avg_daily, months, mean, na.rm = TRUE)
  
  # Return the results as a list
  list(
    daily_avg = avg_daily,
    yearly_avg = avg_year,
    monthly_avg = avg_month
  )
}

current_avg_temp <- avg_daily(current_temp_14_23)
current_avg_mosq <- avg_daily(current_mosq_14_23)                          
future_avg_mosq <- avg_daily(mosquito_future)

#preparing the future temperature raster the same way
#assign dates to future temp raster, as they are not present
dates <- ymd("2001-01-01") + days(0:364)
time(temp_future) <- dates
# Calculate mean for whole year (all layers)
avg_year <- app(temp_future, mean, na.rm = TRUE)

# Calculate mean for each month (group layers by month)
months <- month(dates)
avg_month <- tapp(temp_future, months, mean, na.rm = TRUE)

future_avg_temp <- list(daily_avg = temp_future,
                        yearly_avg = avg_year,
                        monthly_avg = avg_month
)

#4. Differences (temperature and mosquito)----
#calculate rasters for the difference in temp and mosquito abundance between current and future

diff_temp <- list(
  daily_avg = current_avg_temp$daily_avg - future_avg_temp$daily_avg,
  yearly_avg = current_avg_temp$yearly_avg - future_avg_temp$yearly_avg,
  monthly_avg = current_avg_temp$monthly_avg - future_avg_temp$monthly_avg
)

diff_mosq  <- list(
  daily_avg = current_avg_mosq$daily_avg - future_avg_mosq$daily_avg,
  yearly_avg = current_avg_mosq$yearly_avg - future_avg_mosq$yearly_avg,
  monthly_avg = current_avg_mosq$monthly_avg - future_avg_mosq$monthly_avg
)

library(ggthemes)

cp <- c("blue", "red", "white")
cpg <- paletteer_c("ggthemes::Red-Blue Diverging", 30)

plot(diff_temp$yearly_avg, col=cpg)

plot(diff_temp$monthly_avg, col=cpg, range = c(-1, 1))


#plot the differences:

#5. Summarise per commune----
diff_by_commune <- function(communes_path, diff_raster){
  #importing the differences raster
  diff_temp <- diff_raster
  #importing the canton SHP file from SwissTopo
  #Converting the correct projection coordinates for cantons (manually)
  communes <- st_read(communes_path) %>%
    st_make_valid() %>%
    st_transform(crs = "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0") #creating manually the crs EPSG:2056 CRS
  communes_vect <- vect(communes)
  
  #Extract value for each commune
  diff_commune <- extract(diff_temp, communes_vect, fun = mean, na.rm = T)
  
  #Join it to the name of the commune
  diff_stats <- communes %>%
    dplyr::mutate(
      diff_temp = diff_commune[, 2]   # 2nd column = extracted value
    )
  
  return(diff_stats)
}

#temperature:
temp_diff_commune <- diff_by_commune(communes_path, diff_temp$monthly_avg)

# Extract only communes with negative R0 difference
neg_communes <- neg_communes$NAME
temp_diff_neg_communes <- temp_diff_commune[temp_diff_commune$NAME %in% neg_communes, ]

#mosquito:
mosq_diff_commune <- diff_by_commune(communes_path, diff_mosq$monthly_avg)

# Extract only communes with negative R0 difference
neg_communes <- neg_communes$NAME
temp_diff_neg_communes <- temp_diff_commune[temp_diff_commune$NAME %in% neg_communes, ]

matten_bei_interlaken <- temp_diff_neg_communes %>% 
  filter(NAME== "Matten dei Interlaken")

##map_plot----
map_plot <- function(sf_object) {
  ggplot(sf_object) +
    geom_sf(aes(fill = diff_temp)) +
    scale_fill_viridis_c(
      option = "viridis",  # or "magma", "plasma", etc.
      limits = c(-5, 3),  
      na.value = "grey90"
    ) +
    labs(title = "Diff temp per month", fill = "diff_temp") +
    theme_minimal()+
    guides(
      fill = guide_colorbar(
        barwidth = 3,    # Make the width larger
        barheight = 30  # Increase the height for better visibility
      )
    )
}

##column_plot----
col_plot <- function(sf_object) {
  sf_object %>% 
    st_drop_geometry() %>%               # drop geometry for simple data frame
    group_by(NAME) %>%
    summarise(mean_diff_temp = mean(diff_temp, na.rm = TRUE)) %>%
    ungroup()
  
  ggplot(sf_object, aes(x = reorder(NAME, mean_diff_temp), y = mean_diff_temp)) +
    geom_col(fill = "steelblue") +
    coord_flip() +                    # Flip to horizontal bars for better readability (optional)
    labs(x = "Location", y = "Mean Difference Temperature", title = "Mean Difference Temperature by Location") +
    theme_minimal()
}

plot_MbI <- col_plot(matten_bei_interlaken)

##boxplot----


#6. Elevation analysis----
elevation <- diff_by_commune(communes_path, elev)
elevation <- elevation %>%
  rename(elevation = diff_temp)

elevation <- data.frame(
  name = elevation$NAME,
  elevation = elevation$elevation)

elevation_neg_communes <- elevation %>%
  filter(name %in% neg_communes)

ggplot(elevation_neg_communes, aes(x = name, y = elevation)) +
  geom_col() +                       # bar chart with heights = elevation
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +   # rotate labels
  labs(title = "Elevation by Municipality", x = "Municipality", y = "Elevation")
