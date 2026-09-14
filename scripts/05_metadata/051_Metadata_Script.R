#BACKGROUND---------------------------------------------------------------------
# Script:     Metadata_Script.R
# Author:     Reda Zahri
# Date:       July 2025
# Description:
#   - Create Metadata for each municipality (commune) and canton with our three analyses at municipality level (only targeting the historical period 2004-2023)
#   - Components are : 1.Summary of Avg number of days where R0 >= 1               (Transmission suitability)
#                      2.Increase of transmission suitability between time periods (Climate Change)
#                      3.Trend in number of days with of R0 >=1 in past 20 years   (Trend Analysis)
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<

#importing modules
library(sf)
library(dplyr)
library(openxlsx)

#setting working directory
setwd("C:/Users/gs20v219/Documents/1.PROJECTS/West Nile GitHub/West_Nile")



# Creating Metadata for the Canton ----------------------------
#setting paths
summary_path_canton <- "output/02_R0_analysis/shapefiles/R0_summary_canton_04_23.shp"
diff_path_canton    <- "output/03_climate_change_analysis/shapefiles/diff_canton_04_23.shp"
trend_path_canton   <- "output/03_climate_change_analysis/shapefiles/trend_canton_04_23.shp"

# Importing 3 components
summary_sf_canton <- st_read(summary_path_canton, quiet = TRUE)
diff_sf_canton    <- st_read(diff_path_canton, quiet = TRUE)
trend_sf_canton   <- st_read(trend_path_canton, quiet = TRUE)

#data processing and merging 3 components
summary_df_canton <- summary_sf_canton %>%
  st_drop_geometry() %>%
  select(ID_Canton = KANTONSNUM, Canton_Name = NAME, R0_summary = R0_avg)  # adapt column name if needed

diff_df_canton <- diff_sf_canton %>%
  st_drop_geometry() %>%
  select(ID_Canton = KANTONSNUM, Canton_Name = NAME, R0_diff = R0_diff)

trend_df_canton <- trend_sf_canton %>%
  st_drop_geometry() %>%
  select(ID_Canton = KANTONSNUM, Canton_Name = NAME, R0_trend = R0_slope)

#Merge into one metadata table
metadata_canton <- summary_df_canton %>%
  left_join(diff_df_canton, by = c("ID_Canton", "Canton_Name")) %>%
  left_join(trend_df_canton, by = c("ID_Canton", "Canton_Name"))

#Saving Canton's Metada
output_excel <- "output/05_metadata/metadata_canton_2004_2023.xlsx"
write.xlsx(metadata_canton, output_excel)


# Creating Metadata for the Communes ----------------------------
#setting paths
summary_path_commune_04_23 <- "output/02_R0_analysis/shapefiles/R0_summary_commune_04_23.shp"
summary_path_commune_rcp26 <- "output/02_R0_analysis/shapefiles/R0_summary_commune_RCP26.shp"
summary_path_commune_rcp45 <- "output/02_R0_analysis/shapefiles/R0_summary_commune_RCP45.shp"
summary_path_commune_rcp85 <- "output/02_R0_analysis/shapefiles/R0_summary_commune_RCP85.shp"
diff_path_commune_04_23    <- "output/03_climate_change_analysis/shapefiles/diff_commune_04_23.shp"
diff_path_commune_rcp26  <- "output/03_climate_change_analysis/shapefiles/diff_commune_RCP26.shp"
diff_path_commune_rcp45  <- "output/03_climate_change_analysis/shapefiles/diff_commune_RCP45.shp"
diff_path_commune_rcp85  <- "output/03_climate_change_analysis/shapefiles/diff_commune_RCP85.shp"
trend_path_commune_04_23   <- "output/03_climate_change_analysis/shapefiles/trend_commune_04_23.shp"

# Importing 3 components
summary_sf_commune_04_23 <- st_read(summary_path_commune_04_23, quiet = TRUE)
summary_sf_commune_rcp26 <- st_read(summary_path_commune_rcp26, quiet = TRUE)
summary_sf_commune_rcp45 <- st_read(summary_path_commune_rcp45, quiet = TRUE)
summary_sf_commune_rcp85 <- st_read(summary_path_commune_rcp85, quiet = TRUE)
diff_sf_commune_04_23    <- st_read(diff_path_commune_04_23, quiet = TRUE)
diff_sf_commune_rcp26 <- st_read(diff_path_commune_rcp26, quiet = TRUE)
diff_sf_commune_rcp45 <- st_read(diff_path_commune_rcp45, quiet = TRUE)
diff_sf_commune_rcp85<- st_read(diff_path_commune_rcp85, quiet = TRUE)
trend_sf_commune_04_23   <- st_read(trend_path_commune_04_23, quiet = TRUE)

#data processing and merging 3 components
summary_df_commune_04_23 <- summary_sf_commune_04_23 %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, Commune_Name = NAME, ID_Canton = KANTONSNUM, R0_days_04_23 = R0_avg)  # adapt column name if needed

summary_df_commune_rcp26 <- summary_sf_commune_rcp26 %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, R0_days_rcp26 = R0_avg)

summary_df_commune_rcp45 <- summary_sf_commune_rcp45 %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, R0_days_rcp45 = R0_avg)

summary_df_commune_rcp85<- summary_sf_commune_rcp85 %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, R0_days_rcp85 = R0_avg)

diff_df_commune_04_23 <- diff_sf_commune_04_23 %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, R0_diff_04_23 = R0_diff)

diff_sf_commune_rcp26 <- diff_sf_commune_rcp26 %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, R0_diff_rcp26 = R0_diff)

diff_sf_commune_rcp45 <- diff_sf_commune_rcp45 %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, R0_diff_rcp45 = R0_diff)

diff_sf_commune_rcp85<- diff_sf_commune_rcp85 %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, R0_diff_rcp85 = R0_diff)

trend_df_commune_04_23 <- trend_sf_commune_04_23 %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, R0_trend = R0_slope)


# To get the canton names, read the canton shapefile
cantons <- st_read("data/raw/swiss_borders/swissBOUNDARIES3D_1_5_TLM_KANTONSGEBIET.shp")

# Extract just the lookup table: number <-> name, drop geometry, drop duplicates
canton_lookup <- cantons %>%
  st_drop_geometry() %>%
  select(KANTONSNUM, NAME) %>%
  distinct() %>%
  rename(ID_Canton = KANTONSNUM,
         Canton_Name = NAME)

#Merge into one metadata table
metadata_commune <- summary_df_commune_04_23 %>%
  left_join(summary_df_commune_rcp26, by = "ID_Commune") %>% 
  left_join(summary_df_commune_rcp45, by = "ID_Commune") %>% 
  left_join(summary_df_commune_rcp85, by = "ID_Commune") %>%
  left_join(diff_df_commune_04_23, by = "ID_Commune") %>%
  left_join(diff_sf_commune_rcp26, by = "ID_Commune") %>% 
  left_join(diff_sf_commune_rcp45, by = "ID_Commune") %>% 
  left_join(diff_sf_commune_rcp85, by = "ID_Commune") %>% 
  left_join(trend_df_commune_04_23, by = "ID_Commune") %>%
  left_join(canton_lookup, by = "ID_Canton")

#put canton name as fourth column
metadata_commune <- metadata_commune %>%
  relocate(Canton_Name, .after = 3)

# /!\Post-processing duplicates names in communes
# --> can be from separated shapes from the same communes, various different communes with same name
#Why we include in select(ID_Commune = BFS_Nummer)

#Saving Canton's Metada
output_excel <- "output/05_metadata/metadata_commune.xlsx"
write.xlsx(metadata_commune, output_excel)

