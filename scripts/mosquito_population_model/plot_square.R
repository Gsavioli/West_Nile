#####independent of computation part
library(gridExtra)
library(ncdf4)
library(lattice)
library(ggplot2)
library(reshape2)
library(stringr)

nc_path=c("data/minimal_ncdf/mini_max_temp.nc","data/minimal_ncdf/mini_min_temp.nc",
          "data/minimal_ncdf/mini_precip.nc","data/minimal_ncdf/topo.swiss02_ch02.lonlat_CH2018.nc")


RCM_files=list.files("\\\\resstore.unibe.ch\\ispm_bci_research\\ISPM\\CCH\\Lilian\\Data\\CH2018\\Max_temp\\")
RCM_files=str_remove_all(RCM_files,"CH2018_tasmax_")


name_RCM = RCM_files[2]

max_temp_str="\\\\resstore.unibe.ch\\ispm_bci_research\\ISPM\\CCH\\Lilian\\Data\\CH2018\\Max_temp\\CH2018_tasmax_"
min_temp_str="\\\\resstore.unibe.ch\\ispm_bci_research\\ISPM\\CCH\\Lilian\\Data\\CH2018\\Min_temp\\CH2018_tasmin_"
precip_str="\\\\resstore.unibe.ch\\ispm_bci_research\\ISPM\\CCH\\Lilian\\Data\\CH2018\\Precipitation\\CH2018_pr_"

nc_path=c(max_temp_str,min_temp_str,precip_str)
nc_path=paste(nc_path,name_RCM,sep="")
nc_path=c(nc_path,"\\\\resstore.unibe.ch\\ispm_bci_research\\ISPM\\CCH\\Lilian\\Data\\CH2018\\Meta\\topo.swiss02_ch02.lonlat_CH2018.nc")

plot_time_series=T
plot_iter=F

start_index=1
max_time_index=5000
step=5

nc = lapply(nc_path, nc_open)
time = ncvar_get(nc[[1]], "time")
time = round(time[seq(start_index, start_index+min(max_time_index,length(time)), by = step)])-1

origin_index = c(138, 20) # index to search
l = 1 # length of the square around this point for comparison

#definition of the square
start_row = max(1, origin_index[1] - l)
end_row = min(dim(ncvar_get(nc[[1]], "tasmax",start=c(1,1,1),count=c(-1,-1,1)))[1], origin_index[1] + l)
start_col = max(1, origin_index[2] - l)
end_col = min(dim(ncvar_get(nc[[1]], "tasmax",start=c(1,1,1),count=c(-1,-1,1)))[2], origin_index[2] + l)
square_size=(end_row-start_row+1)*(end_col-start_col+1)

# time series data
max_time_series = array(NA, dim = c(length(time), square_size))
min_time_series = array(NA, dim = c(length(time), square_size))
precip_time_series = array(NA, dim = c(length(time), square_size))

# pdf for the extracted square
if(plot_iter){
  path_pdf="data/plots/compiled_plots_nc_square.pdf"
  pdf(path_pdf, width=10, height=5)
}

index_t=1
for (t in time) {
  #print(paste("Iteration :",index_t))
  
  
  # Extract data from the square area
  max_array = ncvar_get(nc[[1]], "tasmax", start = c(start_row, start_col, t), count = c(end_row - start_row + 1, end_col - start_col + 1, 1))
  min_array = ncvar_get(nc[[2]], "tasmin", start = c(start_row, start_col, t), count = c(end_row - start_row + 1, end_col - start_col + 1, 1))
  precip_array = ncvar_get(nc[[3]], "pr", start = c(start_row, start_col, t), count = c(end_row - start_row + 1, end_col - start_col + 1, 1))
  topo_array = ncvar_get(nc[[4]], "height", start = c(start_row, start_col, 1), count = c(end_row - start_row + 1, end_col - start_col + 1, 1))
  
  counter = 1
  
  for (row in 1:(2*l+1)) {
    for (col in 1:(2*l+1)) {
      # Extract and store data for each point in the square
      max_time_series[index_t, counter] = max_array[row, col]
      min_time_series[index_t, counter] = min_array[row, col]
      precip_time_series[index_t, counter] = precip_array[row, col]
      counter = counter + 1
    }
  }
  index_t=index_t+1
  
  if(plot_iter){
    max_plot = levelplot(max_array, main=paste("max temp, day",t))
    min_plot = levelplot(min_array, main=paste("min temp, day",t))
    precip_plot = levelplot(precip_array, main=paste("precip, day",t))
    topo_plot = levelplot(topo_array, main="elevation")
    
    combined_plot = grid.arrange(max_plot, min_plot, precip_plot,topo_plot, nrow = 2)
  }
}

if(plot_iter){
  dev.off()
  
  system(paste0('open "',path_pdf , '"'))
}



max_df = melt(max_time_series, varnames = c("Time", "Point"), value.name = "MaxTemp")
max_df$Time = time

precip_df = melt(precip_time_series, varnames = c("Time", "Point"), value.name = "Precipitation")
precip_df$Time = time

min_df = melt(min_time_series, varnames = c("Time", "Point"), value.name = "MinTemp")
min_df$Time = time

if(plot_time_series){
  plot_max=ggplot(data = max_df, aes(x = Time, y = MaxTemp, group = Point, color = as.factor(Point))) +
    geom_line(alpha = 0.5) + 
    theme_minimal() +
    labs(x = "Time", y = "Max Temperature", title = "Max Temperature for All Points in Square") +
    scale_color_discrete(name = "Point") + 
    theme(legend.position = "none")
  print(plot_max)
  
  plot_precip = ggplot(data = precip_df, aes(x = Time, y = Precipitation, group = Point, color = as.factor(Point))) +
    geom_line(alpha = 0.5) + 
    theme_minimal() +
    labs(x = "Time", y = "Precipitation", title = "Precipitation for All Points in Square") +
    scale_color_discrete(name = "Point") + 
    theme(legend.position = "none")
  print(plot_precip)
  
  plot_min_temp = ggplot(data = min_df, aes(x = Time, y = MinTemp, group = Point, color = as.factor(Point))) +
    geom_line(alpha = 0.5) + 
    theme_minimal() +
    labs(x = "Time", y = "Min Temperature", title = "Min Temperature for All Points in Square") +
    scale_color_discrete(name = "Point") + 
    theme(legend.position = "none")
  print(plot_min_temp)
}



library(dplyr)

mean_precip=precip_df %>% 
  group_by(Point) %>% 
  summarise(mean(Precipitation))
plot(mean_precip$`mean(Precipitation)`)

mean_max=max_df %>% 
  group_by(Point) %>% 
  summarise(mean(MaxTemp))
plot(mean_max$`mean(MaxTemp)`)

mean_min=min_df %>% 
  group_by(Point) %>% 
  summarise(mean(MinTemp))
plot(mean_min$`mean(MinTemp)`)
