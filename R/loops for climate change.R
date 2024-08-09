library(terra)

C=rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/raw/climate/West Nile Climate Scenario data/CH2018_tas_SMHI-RCA_NORESM_EUR44_RCP45_QMgrid_1981-2099restrict_2020_2030.nc")

t=global(C,function(x)all(is.na(x)))

plot(t$global)

t$global

plot(C[[2]])

