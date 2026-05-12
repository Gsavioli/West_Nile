# ------------------------------------------------------------------------------
# Script:     Metadata_Script.R
# Author:     Reda Zahri
# Date:       July 2025
# Description:
#   - Create Metadata for each commune and canton with our three Analysis at municipality level (only targetting the historical period 2004-2023)
#   - Components are : Summary of Avg number of days where R0 >= 1 (Summary)
#   -                  Increase of R0 over the historical period   (Climate Change)
#   -                  Pattern of the R0 behavior over the years   (Trend Analysis)
# ------------------------------------------------------------------------------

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
  select(ID_Canton = KANTONSNUM, R0_diff = R0_diff)

trend_df_canton <- trend_sf_canton %>%
  st_drop_geometry() %>%
  select(ID_Canton = KANTONSNUM, R0_trend = R0_slope)

#Merge into one metadata table
metadata_canton <- summary_df_canton %>%
  left_join(diff_df_canton, by = "ID_Canton") %>%
  left_join(trend_df_canton, by = "ID_Canton")

#Saving Canton's Metada
output_excel <- "output/05_metadata/metadata_canton_2004_2023.xlsx"
write.xlsx(metadata_canton, output_excel)


# Creating Metadata for the Communes ----------------------------
#setting paths
summary_path_commune <- "output/02_R0_analysis/shapefiles/R0_summary_commune_04_23.shp"
diff_path_commune    <- "output/03_climate_change_analysis/shapefiles/diff_commune_04_23.shp"
trend_path_commune   <- "output/03_climate_change_analysis/shapefiles/trend_commune_04_23.shp"

# Importing 3 coponents
summary_sf_commune <- st_read(summary_path_commune, quiet = TRUE)
diff_sf_commune    <- st_read(diff_path_commune, quiet = TRUE)
trend_sf_commune   <- st_read(trend_path_commune, quiet = TRUE)

#data processing and merging 3 components
summary_df_commune <- summary_sf_commune %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, Commune_Name = NAME, ID_Canton = KANTONSNUM, R0_summary = R0_avg)  # adapt column name if needed

diff_df_commune <- diff_sf_commune %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, R0_diff = R0_diff)

trend_df_commune <- trend_sf_commune %>%
  st_drop_geometry() %>%
  select(ID_Commune = BFS_NUMMER, R0_trend = R0_slope)

#Merge into one metadata table
metadata_commune <- summary_df_commune %>%
  left_join(diff_df_commune, by = "ID_Commune") %>%
  left_join(trend_df_commune, by = "ID_Commune")

# /!\Post-processing duplicates names in communes
# --> can be from separated shapes from the same communes, various different communes with same name
#Why we include in select(ID_Commune = BFS_Nummer)

#Saving Canton's Metada
output_excel <- "output/05_metadata/metadata_commune_2004_2023.xlsx"
write.xlsx(metadata_commune, output_excel)

