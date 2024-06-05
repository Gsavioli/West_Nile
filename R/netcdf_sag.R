


# Check if 'ncdf4' package is installed, install it if not

install.packages("ncdf4")
install.packages("ncdump")
library(ncdf4)
library(ncdump)
library(lattice)


# Open the NetCDF file
setwd("C:/r_projects")
ncfile_path <-
  "C:/r_projects/WestNile/TminM_ch01r.swiss.lv95_197101010000_197112010000.nc"
nc <- nc_open(ncfile_path)

#look at the variables
nc

# Read the time dimension to identify indices for days of interest
time_dim <- ncvar_get(nc, "time")

# Define indices for the two days you want to extract
# For example, assuming day 1 and day 5 in the dataset
day1_index <- 1
day2_index <- 5

# Extract the grids for the specified days for the variable TminM
grid_day1 <-
  ncvar_get(nc,
            "TminM",
            start = c(1, 1, day1_index),
            count = c(-1,-1, 1))
grid_day2 <-
  ncvar_get(nc,
            "TminM",
            start = c(1, 1, day2_index),
            count = c(-1,-1, 1))

#function to have a quick look
image(grid_day1)
image(grid_day2)
levelplot(grid_day1)
levelplot(grid_day2)
grid_day1
levelplot(exp(grid_day1))
biting_rate=exp(grid_day1)
biting_rate/grid_day2

image(grid_day1>-10)

# Define a function to apply an equation to the grids
# Here, as an example, we'll use a simple element-wise operation: f(x, y) = a*x + b*y + c
# where 'a', 'b', and 'c' are parameters, and 'x', 'y' are the input grids
apply_equation_to_grids <- function(x, y, a, b, c) {
  result <- a * x + b * y + c
  return(result)
}

# Apply the function to the grids with example parameters 'a' = 1, 'b' = 2, and 'c' = 3
result_grid <-
  apply_equation_to_grids(grid_day1,
                          grid_day2,
                          a = 1,
                          b = 2,
                          c = 3)

# Process the result as needed (e.g., print, visualize, save)

#better function to plot with
#install.packages("lattice)
library(lattice)

levelplot(result_grid)

# Close the NetCDF file
nc_close(nc)
