library(terra)

#the data from mété0suisse has data from 2022 and 2022.
Climate_2022_avgTESt = rast("C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/raw/climate/2022/TabsD_ch02.lonlat_20220101000000_20231231000000.nc")
plot(Climate_2022_avgTESt[[1]])
plot(Climate_2022_avgTESt[[100]])
values(Climate_2022_avgTESt)

climate_2022 <- subset(Climate_2022_avgTESt, 1:365)

terra::writeRaster(climate_2022, "C:/Users/Giulia/Documents/1.PROJECTS/West Nile GitHub/West_Nile/data/processed/2022_averageTabsD.tif", overwrite=TRUE)



#troubleshooting (missing data for second part of 2022)
values(climate_2022)
values(Climate_2022_avgTESt)

print(datatype(Climate_2022_avgTESt))

# Check for any non-NA values
any(!is.na(values(Climate_2022_avgTESt)))

# Get a summary of the raster values - THIS SHOWS THAT HALF THE DATA IS MISSING FOR 2023!!!
summary(Climate_2022_avgTESt)

# Check the first few non-NA values
head(na.omit(values(Climate_2022_avgTESt)))

sum(!is.na(as.vector(global(Climate_2022_avgTESt, fun = "mean"))))
which(!is.na(as.vector(global(Climate_2022_avgTESt, fun = "mean"))))
plot(Climate_2022_avgTESt[[1]])
summary(Climate_2022_avgTESt[[1]])
global(Climate_2022_avgTESt, fun = "summary")


plot(is.na(Climate_2022_avgTESt[[1]]), main="NA distribution in layer 1")
print(Climate_2022_avgTESt)

print(summary(Climate_2022_avgTESt[[1]]))    # Jan 1, 2022
print(summary(Climate_2022_avgTESt[[365]]))  # Dec 31, 2022
print(summary(Climate_2022_avgTESt[[366]]))  # Jan 1, 2022
print(summary(Climate_2022_avgTESt[[730]]))  # Dec 31, 2022


#CONCLUSION- data for 2023 is incomplete - use 2022 data instead.