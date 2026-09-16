#function to get from array to vector without NA
library(data.table)

#function to transform an array of geographical value into a data.table with removal of missing values
#we suppose that the longitude corresponds to the rows of the array
flat_NA_omit =function(array_value, lon_lat_grid){
  return(data.table(lon_lat_grid, value = c(array_value))[!is.na(value)])
}

#same function but in addition we remove elevation
#in elevation_bool true implies keep
flat_NA_elevation_omit =function(array_value, lon_lat_grid, elevation_bool,common_NA){
  return(data.table(lon_lat_grid, value = c(array_value))[!is.na(value)&elevation_bool&!common_NA])
}

#simple version once refined latitude and longitude are stored (if harmonization of missing values)
simple_flat = function(array_value, elevation_bool,common_NA){
  vect=c(array_value)
  vect=vect[which(!is.na(vect)&elevation_bool&!common_NA)]
  return(vect)
}

#function to transform the vector back to the geographical array
#we suppose that the longitude corresponds to the rows of the array
back_to_array <- function(vector_refined, lon_refined, lat_refined,lon_orig,lat_orig) {
  
  result_matrix <- matrix(NA, nrow = length(lon_orig), ncol = length(lat_orig))
  
  # transform the latitude and longitude into index
  lat_indices <- match(lat_refined, lat_orig)
  lon_indices <- match(lon_refined, lon_orig)
  
  #matrix indices construction
  index <- cbind(lon_indices, lat_indices)
  
  result_matrix[index] <- vector_refined
  return(result_matrix)
}

harmonize_missing_values <- function(matrix_list) {
  
  # dimensions of the first matrix
  n_rows <- nrow(matrix_list[[1]])
  n_cols <- ncol(matrix_list[[1]])
  
  # Initialization of a matrix to store the positions of NAs
  na_positions <- matrix(FALSE, nrow = n_rows, ncol = n_cols)
  
  # Identify all NA positions across all matrices
  for (m in matrix_list) {
    na_positions <- na_positions | is.na(m)
  }
  
  return(c(na_positions))
}



# #verification
# nc=nc_open("data/TminM_ch01r.swiss.lv95_197101010000_197112010000.nc")
# 
# test=ncvar_get(nc,"TminM",start = c(1,1,1),count=c(-1,-1,1))
# which(is.na(test))
# lon_orig=ncvar_get(nc,"E")
# lat_orig=ncvar_get(nc,"N")
# 
# lon_lat_grid=expand.grid("lon"=lon_orig,"lat"=lat_orig)
# library(data.table)
# 
# orig_array=back_to_array(dt$value,dt$lon,dt$lat,lon_orig,lat_orig)
# image(orig_array)
# 
# all(orig_array==test,na.rm = T)

# #efficiency comparison between data.table and dataframe
# start=Sys.time();
# for(i in 1:100){
#   geo_grid=expand.grid("lon"=lon,"lat"=lat)
#   geo_grid$value=c(test)
#   geo_grid=na.omit(geo_grid)
# }
# print(Sys.time()-start)
# 
# start=Sys.time();
# for(i in 1:100){
#   geo_grid=expand.grid("lon"=lon,"lat"=lat)
#   dt <- data.table(geo_grid, value = c(test))
#   dt <- dt[!is.na(value)]
# }
# print(Sys.time()-start)



