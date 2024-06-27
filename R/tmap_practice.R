install.packages("tmap")
library(tmap)
data("World")
data("women")
tm_shape(World)+
  tm_polygons(women)

ch = World[World$name=="Switzerland"] #switzerland doesn't exist in World!

install.packages(c("tmap", "osmdata", "sf"))
library(tmap)
library(osmdata)
library(sf)

ch = opq("Switzerland") %>%
  add_osm_feature(key = "admin_level", value = "2") %>%
  osmdata_sf()
ch


# https://www.geoboundaries.org/
# https://www.youtube.com/watch?v=QCRSjbyQT4A&list=PLLL07lAgiKzN7wTHrQS8sYT2WECbocY6m

library(tmap)
data(World, metro)






for(i in 1:100){
  i*2
}
i=5
while(i>3){
  i=i+1
  print(i)
}

#testing out outline of switzerland----

library(sf)
library(ggplot2)

# Read the shapefile
switzerland <- st_read("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp")

switzerland <- st_make_valid(switzerland)

# Create the map
ggplot() +
  geom_sf(data = switzerland, fill = NA, color = "black", size = 0.5) +
  coord_sf() +
  theme_void() +
  labs(title = "High-Resolution Outline Map of Switzerland with Cantons")


# (*)swiss outline gribouillage lilian----
library(rnaturalearth)
install.packages("geofacet")
library(geofacet)
install.packages("crayon")
library(crayon)
switzerland=st_read("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp")
switzerland=st_transform(switzerland,crs=4326)
plot(switzerland$geometry)

switzerland=switzerland$geometry

switzerland <- st_cast(switzerland, "POLYGON")
switzerland <- st_make_valid(switzerland)

world <- ne_countries(scale = "medium", returnclass = "sf")

