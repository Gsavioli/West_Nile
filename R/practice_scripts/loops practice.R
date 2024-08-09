library(raster)
#USE pply (not lapply) - USE INDEX 1,2, TO DO THIS WHEN CREATING THE SUM RASTER FOR THE RISK MAP 
# Set the directory where your rasters are stored
raster_dir <- "path/to/your/raster/directory"

# Get a list of all raster files in the directory
raster_files <- list.files(raster_dir, pattern = "\\.tif$", full.names = TRUE)

# Read the rasters into a list using lapply()
raster_list <- lapply(raster_files, raster)


#USE THIS TO DO THE R0 CALCULATIONS



for(i in 1:365){
  print(i)
  Climate_grid_day=Temp[[i]]
  print(levelplot(Climate_grid_day))
}
Climate_grid=Climate_grid[[8]]


library(raster)
library(terra)
library(rasterVis)

climate_raster = rast("C:/Users/Giulia/Documents/West Nile GitHub/West_Nile/data/processed/climate_R0.tif")

# Define your operation function
# This is a placeholder - replace with your actual function

at_fun = function(temp,day) {
  return(-6.74*1^-5*(temp-8.72)*(temp-250.6))
}

bct_fun = function(temp,day) {
  return(1.03*10^-3 * temp*(temp-14.02)*sqrt(34.76-temp))
}

mt_fun = function(temp,day) {
  return(1/(-5.24*temp + 178.32))
}

EIPt_fun = function(temp,day) {
  return(-0.14*(temp-5.43)*(temp-34.36))
}

R0_fun = function() {
  return(((at^2*p*bct*exp(-mt*EIPt)*M)/(rb*B*mt))^0.5)
}

#create a list of functions
function_list <- list(at = at_fun, bct = bct_fun, mt = mt_fun, EIPt = EIPt_fun, R0 = R0_fun)

n_funcs = length(function_list)

result_list = vector("list", n_funcs)
names(result_list) = names(function_list)


# Apply each function to the raster stack
for (i in 1:n_funcs) {
  func_name <- names(function_list)[i]
  current_func <- function_list[[i]]
  
  # Create a new SpatRaster for this function's results
  result_list[[func_name]] <- rast(climate_raster)
  
  # Apply the function to each layer
  for (day in 1:nlyr(climate_raster)) {
    daily_layer <- climate_raster[[day]]
    result_layer <- app(daily_layer, function(x) current_func(x, day))
    result_list[[func_name]][[day]] <- result_layer
    
    cat("Processed day", day, "for function", func_name, "\n")
  }
}


#Exercises from Perplexity ----
#print numbers 1 through 10
for (i in 1:10) {
  print(i)
  
}

#print sum of numbers 1 to 100
sum = 0
for (i in 1:100) {
  sum = sum+i
  }
print(sum)

#print the list of fruits with the number of characters in each fruit name
fruits = c("apple", "banana", "cherry", "date")

for (fruit in fruits) {
  print(paste(fruit, "has", nchar(fruit), "characters"))
  
}

#print the value of the squares of 10 random nunmbers between 1 and 100

random.numbers = sample(1:100, 10)
squares = numeric(10)

for (i in 1:10) {
 squares[i] = random.numbers[i]^2
  
}
print(squares)

#given a list of vectors, caculate the sum of each vector

my_list <- list(a=1:5, b=6:10, c=11:15)
for (i in 1:length(my_list)) {
  print(paste("Sum of", names(my_list)[i], "is", sum(my_list[[i]])))
}

#create a list that iterates all the letters of the alphabet and prints
#them next to their ASCII code

letter_list <- as.list(letters)
for (i in 1:26) {
  print(paste("ASCII code for", letter_list[[i]], "is", as.integer(charToRaw(letter_list[[i]]))))
}

#nested loops
for (i in 1:5) {
  for (j in 1:5) {
    print(paste(i, "x", j, "=", i*j))
    
  }
  
}
