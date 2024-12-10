#Information----

#Title: "Bird limit nesting"
#Author: Giulia Savioli 
#Date: November 2024

##Goals----
# To create a raster with bird abundances for the species included in the model
#which is limited to the nesting season of each individual species. 

##Data Sources----
#Bird abundance data from Vogelwarte, Jérôme Guélat.
#limits of the nesting season, reasoning: 


rm(list = ls())
gc()

#Install packages----

#install.packages("terra")
#install.packages("ggplot2")
#install.packages("sf")
#install.packages("tmap")

library(terra)
library(raster)

#Load bird data
amsel=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/birds/amsel.tif")
elster=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/birds/elster.tif")
haussperling=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/birds/haussperling.tif")
stockente=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/birds/stockente.tif")
nebelkraehe=rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/birds/nebelkrähe.tif")

#define nesting periods for each species (source: Jérôme Guélat)
# 1.	Common blackbird, Amsel, (Turdus merula): 15.03 – 31.07 (74-212)
# 2.	Eurasian magpie, Elster, (Pica pica): 01.04 – 31.07 (91-212)
# 3.	House Sparrow, Haussperling, (Passer domesticus): 15.04 – 31.08 (105-243)
# 4.	Mallard, Stockente, (Anas platyrhynchos): 15.03 – 31.07 (74-212)
# 5.	Hooded crow, Nebelkrähe, (Corvus cornix): 15.03 – 30.06 (74-181)

#create an empty raster with the right resolution and 365 layers
nest_amsel <- rast(amsel, nlyrs=365)
names(nest_amsel) <- paste0("day", 1:365)

# Define the nesting period
start_day <- 74  
end_day <- 212   

# Fill layers
for (i in 1:365) {
  if (i >= start_day && i <= end_day) {
    nest_amsel[[i]] <- amsel
  } else {
    nest_amsel[[i]] <- 0
  }
  
  if (i %% 5 == 0) {
    cat("\rProcessing layer", i, "of 365")
    flush.console()
  }
}

terra::writeRaster(nest_amsel, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/nest_amsel.tif", overwrite=TRUE)

#create an empty raster with the right resolution and 365 layers
nest_elster <- rast(elster, nlyrs=365)

# Define the nesting period
start_elster <- 91
end_elster <- 212

# Fill layers
for (i in 1:365) {
  if (i >= start_day && i <= end_day) {
    nest_elster[[i]] <- amsel
  } else {
    nest_elster[[i]] <- 0
  }
  
  if (i %% 5 == 0) {
    cat("\rProcessing layer", i, "of 365")
    flush.console()
  }
}

terra::writeRaster(nest_elster, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/nest_elster.tif", overwrite=TRUE)

#create an empty raster with the right resolution and 365 layers
nest_hauss <- rast(haussperling, nlyrs=365)

# Define the nesting period
start_hauss <- 105
end_hauss <- 243

# Fill layers
for (i in 1:365) {
  if (i >= start_day && i <= end_day) {
    nest_hauss[[i]] <- amsel
  } else {
    nest_hauss[[i]] <- 0
  }
  
  if (i %% 5 == 0) {
    cat("\rProcessing layer", i, "of 365")
    flush.console()
  }
}

terra::writeRaster(nest_hauss, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/nest_hauss.tif", overwrite=TRUE)

#create an empty raster with the right resolution and 365 layers
nest_stock <- rast(stockente, nlyrs=365)

# Define the nesting period
start_stock <- 74
end_stock <- 212 

# Fill layers
for (i in 1:365) {
  if (i >= start_day && i <= end_day) {
    nest_stock[[i]] <- amsel
  } else {
    nest_stock[[i]] <- 0
  }
  
  if (i %% 5 == 0) {
    cat("\rProcessing layer", i, "of 365")
    flush.console()
  }
}

terra::writeRaster(nest_stock, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/nest_stock.tif", overwrite=TRUE)

#create an empty raster with the right resolution and 365 layers
nest_nebel <- rast(nebelkraehe, nlyrs=365)

# Define the nesting period
start_nebel <- 74
end_nebel <- 181

# Fill layers
for (i in 1:365) {
  if (i >= start_day && i <= end_day) {
    nest_nebel[[i]] <- amsel
  } else {
    nest_nebel[[i]] <- 0
  }
  
  if (i %% 5 == 0) {
    cat("\rProcessing layer", i, "of 365")
    flush.console()
  }
}

terra::writeRaster(nest_nebel, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/nest_nebel.tif", overwrite=TRUE)

