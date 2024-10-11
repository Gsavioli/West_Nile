#Information----
  
  #Title: "Script2-Statistics"
  #Author: Giulia Savioli & Lilian Goepp 
  #Date: June 2024
  
  ##Goals----
# To compare the R0 model outputs for the years 2023 and 2030, created in
#Script 2

#Install packages----
install.packages("dplyr")

library(terra)
library(raster)
library(sf)
library(ggplot2)
library(dplyr)

#1.Make single excel of all years and communes----
#make a single excel file with communes and R0 number of days more than one
#for both years

year_2023 <- read.csv("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/tables/R0_sum_per_commune_2023.csv")
year_2030 <- read.csv("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/tables/R0_sum_per_commune_2030.csv")

year_2023 <- year_2023 %>% 
  rename(R0_days_2023 = RasterValue)

year_2030 <- year_2030 %>% 
  rename(R0_days_2030 = RasterValue)

combined_2023_2030 <- year_2023 %>% 
  left_join(year_2030 %>% select(NAME, R0_days_2030), by = "NAME")

combined_2023_2030$diff <- combined_2023_2030$R0_days_2030 - combined_2023_2030$R0_days_2023

write.csv(combined_2023_2030, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/tables/R0_sum_diff_per_commune_2023-2030.csv")


#2. Make differences map----
#make a map which is the difference between 2023 and 2030
#use the two different R0 risk maps, and just subtract one from the other

R0_2030 <- rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/sum_rasterR0_2030.tif")
R0_2023 <- rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/sum_rasterR0_2023.tif")

diff_sum_raster_R0 <- R0_2030 - R0_2023

#import outline map of CH
# Read the shapefile and make it valid
#(because there were issues with the geometry before)
switzerland <- st_read("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp")
switzerland <- st_make_valid(switzerland)

# Manually create the EPSG:2056 CRS
crs_2056 <- "+proj=somerc +lat_0=46.9524055555556 +lon_0=7.43958333333333 +k_0=1 +x_0=2600000 +y_0=1200000 +ellps=bessel +towgs84=674.374,15.056,405.346,0,0,0,0 +units=m +vunits=m +no_defs"

# Manually create the EPSG:4326 CRS
crs_4326 <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"

# Transform the coordinates manually
switzerland <- st_transform(switzerland, crs = crs_4326)

# Verify the transformation
print(st_crs(switzerland))
print(st_bbox(switzerland))

#make the plot to be exported
df_diff_sum_raster_R0 = as.data.frame(diff_sum_raster_R0, xy=TRUE, na.rm=TRUE)

R0_plot_diff = ggplot() +
  geom_raster(data = df_diff_sum_raster_R0, aes(x=x, y=y, fill=sum)) +
  scale_fill_viridis_c() +
  theme_minimal()

R0_plot_diff <- R0_plot_diff +
  geom_sf(data = switzerland, fill = NA, color = "white", size = 0.5) +
  coord_sf()

R0_plot_diff = R0_plot_diff +
  ggtitle("Difference in number of days for which R0 is >= 1, between year 2030 and 2023 (2030 minus 2023)")+
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )+
  labs(x="", y="")

R0_plot_diff

ggsave("R0_plot_diff.png", plot = R0_plot_diff,
       path = "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/output/figures",
       width = 6, height = 4, units = "in", dpi = 300)


#3. Statistics??----

#import the two tables
