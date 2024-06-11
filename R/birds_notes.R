#Information----

#Title: "birds"
#Author: Giulia Savioli & Lilian Goepp 
#Date: March 2024
#Goal: to investigate bird density data, delivered by Vogelwarte

install.packages("terra")
install.packages("lattice")

library(terra)
library(raster)

correct_index=function(mat) {
  return(t(mat[nrow(mat):1, ]))
} 

Bird_grid=rast("C:/r_projects/WestNile/birds/alpenbirkenzeisig.tif")
print(Bird_grid)
library(rasterVis)

Climate_grid=rast("C:/r_projects/WestNile/TminM_ch01r.swiss.lv95_197101010000_197112010000.nc")

Climate_grid

levelplot(Bird_grid)
project(Bird_grid, Climate_grid)
project(Bird_grid, "EPSG:4326")
project(Climate_grid, "EPSG:4326")


Bird_grid = project(Bird_grid, "EPSG:4326")
Climate_grid = project(Climate_grid, "EPSG:4326")


crs(Bird_grid) = "EPSG:21781"


levelplot(correct_index(as.matrix(Bird_grid)))

A=as.matrix(A)
1:10
A[3:1,]


func=function(x){
  return(2*x)
}



func(4)
func(6)


#resample uses a bilinear approach - a method to harmonise the pixels
resample()
