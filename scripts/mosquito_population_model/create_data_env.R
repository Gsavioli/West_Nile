################# netcdf files loading, can take long

# create data interpretation environment
Data_interpretation = new.env()


# # minimal input_paths
# Data_interpretation$input_path$UNL_input_path_temp_max="../../File_giulia/Max_temp_raw/CH2018_2025_2040_avgr_RCP85_max_temp.nc"
# 
# Data_interpretation$input_path$UNL_input_path_temp_min="../../File_giulia/Min_temp_raw/CH2018_2025_2040_avgr_RCP85_min_temp.nc"
# 
# Data_interpretation$input_path$UNL_input_path_precip="../../File_giulia/Precip_raw/CH2018_2025_2040_avgr_RCP85_precip.nc"
# 
# Data_interpretation$input_path$UNL_input_path_dens="../../File_giulia/Demography_raw/Wang_2025_2040_avgr_ssp3.nc"
# 
# Data_interpretation$input_path$UNL_input_path_topo="data/minimal_ncdf/topo.swiss02_ch02.lonlat_CH2018.nc"

# minimal input_paths
Data_interpretation$input_path$UNL_input_path_temp_max="data/minimal_ncdf/Clean_observed/Combined_TmaxD.swiss.lv95_20000101_20240229.nc"

Data_interpretation$input_path$UNL_input_path_temp_min="data/minimal_ncdf/Clean_observed/Combined_TminD.swiss.lv95_20000101_20240229.nc"

Data_interpretation$input_path$UNL_input_path_precip="data/minimal_ncdf/Clean_observed/Combined_PrecipD.swiss.lv95_20000101_20240229.nc"

Data_interpretation$input_path$UNL_input_path_topo="data/minimal_ncdf/topo.swiss02_ch02.lonlat_CH2018.nc"

library(ncdf4)
print("loading maximum temperature...")
Data_interpretation$input_nc$max_temp_nc=nc_open(Data_interpretation$input_path$UNL_input_path_temp_max)
print("loading minimum temperature...")
Data_interpretation$input_nc$min_temp_nc=nc_open(Data_interpretation$input_path$UNL_input_path_temp_min)
print("loading precipitation...")
Data_interpretation$input_nc$precip_nc=nc_open(Data_interpretation$input_path$UNL_input_path_precip)
print("loading topography...")
Data_interpretation$input_nc$topo_nc=nc_open(Data_interpretation$input_path$UNL_input_path_topo)

Data_interpretation=as.list(Data_interpretation)



