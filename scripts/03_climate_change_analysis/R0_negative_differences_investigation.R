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

temp_current <- date_restrict(temp_current) #restrict to 2014-2023
mosquito_current <- date_restrict(mosquito_current) #restrict to 2014-2023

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

current_avg_temp <- avg_daily(temp_current)
current_avg_mosq <- avg_daily(mosquito_current)                          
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
  daily_avg = future_avg_temp$daily_avg - current_avg_temp$daily_avg,
  yearly_avg = future_avg_temp$yearly_avg - current_avg_temp$yearly_avg,
  monthly_avg = future_avg_temp$monthly_avg - current_avg_temp$monthly_avg 
)


diff_mosq  <- list(
  daily_avg = future_avg_mosq$daily_avg- current_avg_mosq$daily_avg,
  yearly_avg = future_avg_mosq$yearly_avg - current_avg_mosq$yearly_avg,
  monthly_avg = future_avg_mosq$monthly_avg - current_avg_mosq$monthly_avg
)



diff_plot <- function(raster) {
rng <- range(raster[], na.rm=TRUE)
min_abs <- min(abs(rng))
my_breaks <- seq(-min_abs, min_abs, length.out=31)
my_colors <- colorRampPalette(c("blue", "white", "red"))(30)

plot(raster, col = my_colors, breaks = my_breaks)
}

diff_plot(diff_temp$yearly_avg)
diff_plot(diff_temp$monthly_avg)
diff_plot(diff_mosq$yearly_avg)
diff_plot(diff_mosq$monthly_avg$X7)


#plot the differences:

#5. Summarise per commune----
diff_by_commune <- function(communes_path, diff_raster){

  #importing the canton SHP file from SwissTopo
  #Converting the correct projection coordinates for cantons (manually)
  communes <- st_read(communes_path) %>%
    st_make_valid() %>%
    st_transform(crs = "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0") #creating manually the crs EPSG:2056 CRS
  communes_vect <- vect(communes)
  
  #Extract value for each commune
  diff_commune <- terra::extract(diff_raster, communes_vect, fun = mean, na.rm = T)
  
  #Join it to the name of the commune
  diff_commune_shp <- communes %>%
    dplyr::mutate(
      diff_raster = diff_commune[, 2]   # 2nd column = extracted value
    )
  
  return(diff_commune_shp)
}

temp_diff_commune_yr <- diff_by_commune(communes_path, diff_temp$yearly_avg)
temp_diff_commune_mnth <- diff_by_commune(communes_path, diff_temp$monthly_avg$X8)
mosq_diff_commune_yr <- diff_by_commune(communes_path, diff_mosq$yearly_avg)
mosq_diff_commune_mnth <- diff_by_commune(communes_path, diff_mosq$monthly_avg$X9)


#plot differences by commune, for all communes
plot_diff_by_commune <- function(diff_commune_shp, communes_path, diff_name, fill, title) {

  diff_sf <- data.frame(diff_commune_shp$NAME, diff_commune_shp$diff_raster)
  names(diff_sf) <- c("NAME", diff_name)
  
  plot_diff_commune <- ggplot(diff_commune_shp) +
    geom_sf(aes(fill = diff_raster)) + #here we plot the SHP file, so the variable is named diff_raster
    scale_fill_gradient2(
      low = "blue", mid = "white", high = "red", midpoint = 0,
      na.value = "grey",  # color for NA values (missing data)
      guide = guide_colorbar(
        barwidth = 2,
        barheight = 20
      )
    )+
    theme_minimal() +
    labs(fill = fill) +
    ggtitle(title)
  
  return(plot_diff_commune)
}
  
plot_temp_diff_yr <- plot_diff_by_commune(temp_diff_commune_yr, communes_path, "diff_temp", "Temperature \n Difference", "Temperature Difference by Commune")
plot_temp_diff_mth <- plot_diff_by_commune(temp_diff_commune_mnth, communes_path, "diff_temp", "Temperature Difference", "Temperature Difference by Commune")
plot_mosq_diff_yr <- plot_diff_by_commune(mosq_diff_commune_yr, communes_path, "diff_mosq", "Mosquito Difference", "Mosquito Difference by Commune")
plot_mosq_diff_mnth <- plot_diff_by_commune(mosq_diff_commune_mnth, communes_path, "diff_mosq", "Mosquito Difference", "Mosquito Difference by Commune")


# Extract only communes with negative R0 difference

plot_diff_neg_communes <- function(diff_commune_shp, neg_communes, fill, title) {
  
  diff_neg_commune_shp <- diff_commune_shp[diff_commune_shp$NAME %in% neg_communes, ]
  
  plot_temp_diff_commune <- ggplot(diff_neg_commune_shp) +
  geom_sf(aes(fill = diff_raster)) +
  scale_fill_gradient2(
    low = "blue", mid = "white", high = "red", midpoint = 0,
    guide = guide_colorbar(
      barwidth = 2,
      barheight = 20)
    )+
  theme_minimal() +
  labs(fill = fill) +
  ggtitle(title)
 
}

plot_neg_communes_temp <- plot_diff_neg_communes(temp_diff_commune_yr, neg_communes, "Temperature Difference", "Temperature \n Difference by Commune - average year")
plot_neg_communes_mosq <- plot_diff_neg_communes(mosq_diff_commune_yr, neg_communes, "Mosquito Difference", "Mosquito \n Difference by Commune - average year")


#make plots of the differences, and find the ones that have negative diffs for temperature and mosquitoes

#temperature
#make data frame
diff_sf_temp <- data.frame(temp_diff_commune_yr$NAME, temp_diff_commune_yr$diff_raster)
names(diff_sf_temp) <- c("name", "diff_temp")

#make plot
ggplot(diff_sf_temp, aes(x = name, y = diff_temp)) +
  geom_col() +                    # geom_col() for pre-summarized heights
  theme_minimal() +
  labs(x = "Name", y = "diff_temp", title = "Bar chart of diff_temp by commune") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # tilt x labels if needed

#check if any negatives, and return names of the negatives
all(diff_sf_temp$diff_temp > 0)
temp_neg_communes <- diff_sf_temp$name[diff_sf_temp$diff_temp <= 0]
plot_temp_neg_communes <- diff_sf_temp[diff_sf_temp$diff_temp <0, ]

temp_neg_communes_neg_R0 <- diff_sf_temp[diff_sf_temp$name %in% neg_communes, ]
  

#plot negatives
ggplot(temp_neg_communes_neg_R0, aes(x = name, y = diff_temp)) +
  geom_col() +                    # geom_col() for pre-summarized heights
  theme_minimal() +
  labs(x = "Name", y = "diff_temp", title = "Bar chart of diff_temp by commune") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # tilt x labels if needed





#mosquito

#make data frame
diff_sf_mosq <- data.frame(mosq_diff_commune_yr$NAME, mosq_diff_commune_yr$diff_raster)
names(diff_sf_mosq) <- c("name", "diff_mosq")



#make plot
ggplot(diff_sf_mosq, aes(x = name, y = diff_mosq)) +
  geom_col() +                    # geom_col() for pre-summarized heights
  #scale_y_log10() +               # log10 scale on y-axis
  theme_minimal() +
  labs(x = "Name", y = "diff_mosq (log scale)", title = "Bar chart of diff_mosq by commune") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # tilt x labels if needed

#check if any negatives, and return names of the negatives
all(diff_sf_mosq$diff_mosq > 0)
mosq_neg_communes <- diff_sf_mosq$name[diff_sf_mosq$diff_mosq <= 0]

mosq_neg_communes <- diff_sf_mosq[diff_sf_mosq$diff_mosq <0, ]
mosq_neg_communes_neg_R0 <- diff_sf_mosq[diff_sf_mosq$name %in% neg_communes, ]

#make plot
ggplot(mosq_neg_communes_neg_R0, aes(x = name, y = diff_mosq)) +
  geom_col() +                    # geom_col() for pre-summarized heights
  #scale_y_log10() +               # log10 scale on y-axis
  theme_minimal() +
  labs(x = "Name", y = "diff_mosq (log scale)", title = "Bar chart of diff_mosq by commune") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # tilt x labels if needed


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
