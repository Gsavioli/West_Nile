library(ncdf4)
library(rasterVis)
library(gridExtra)
library(magick)
library(ggplot2)
library(reshape2)
library(scales)

plotLogfunc=function(mat,main="",log_fixed_range=c(-1,8)){
  
  df_plot <- melt(t(log10(mat)))
  df_plot$Var1=lat[df_plot$Var1]
  df_plot$Var2=lon[df_plot$Var2]
  names(df_plot) <- c("Lattitude", "Longitude", "LogValue")
  
  breaks_color=(log_fixed_range[1]+1):log_fixed_range[2]
  
  p <- ggplot(df_plot, aes(x=Longitude, y=Lattitude, fill=LogValue)) +
    geom_tile(color = NA) + 
    scale_fill_gradientn(
      colors = c("lightslateblue", "#d9f0a3", "red", "black"),
      limits = log_fixed_range,  # Set limits to include all theoretical breaks
      breaks = breaks_color,  # All desired breaks
      labels = 10**breaks_color,  # Convert breaks back to original scale
      guide = guide_colorbar(title = "Log10 scale"),
      na.value = "white",
      oob = squish
    ) +
    labs(x = "Longitude (degree east)", y = "Lattitude (degree north)") +
    theme_classic() +
    theme(panel.border = element_rect(colour = "black",
                                      fill=NA, linewidth=0.5))+
    coord_fixed()+
    ggtitle(main)
  return(p)
}

log_plot=T
gif_creation=T
gif_frame=14
open_pdf = T
frame_skip=T
log_fixed_range <- c(-1, 6)

path_result_nc <- "data/culex_test_year.nc"
result_nc <- nc_open(path_result_nc)
time <- ncvar_get(result_nc, "time")
adult_diap <- ncvar_get(result_nc, "adult_diap")
adult <- ncvar_get(result_nc, "adult")
egg =ncvar_get(result_nc,"egg")
larvae= ncvar_get(result_nc,"larvae")
lon = ncvar_get(result_nc,"lon")
lat = ncvar_get(result_nc,"lat")

# list to store the file names of the saved plots
plot_files <- list()

#name of pdf file
path_pdf = "data/plots/Culex/compiled_pdf.pdf"
pdf(path_pdf, width=10, height=5)

index_frame=1
for (i in 1:length(time)) {
  if (frame_skip){
    if (i%%gif_frame!=1){
      next
    }
  }
  print(paste("saving plot of iteration ",i-1))
  if(log_plot){
    
    adult_plot <- plotLogfunc(adult[,,i], main=paste("Iteration", i-1, "adult"),log_fixed_range)
    egg_diap_plot <- plotLogfunc(adult_diap[,,i], main=paste("Iteration", i-1, "diapausing adult"),log_fixed_range)
    egg_plot <- plotLogfunc(egg[,,i], main=paste("Iteration", i-1, "egg"),log_fixed_range)
    juvenile_plot <- plotLogfunc(larvae[,,i], main=paste("Iteration", i-1, "larvae"),log_fixed_range)
    
    combined_plot <- grid.arrange(adult_plot, egg_diap_plot, egg_plot,juvenile_plot, nrow = 2)
  }else{
    adult_plot <- levelplot(adult[,,i], main=paste("Iteration", i-1, "adult"))
    egg_diap_plot <- levelplot(egg_diap[,,i], main=paste("Iteration", i-1, "diapausing egg"))
    egg_plot <- levelplot(egg[,,i], main=paste("Iteration", i-1, "egg"))
    juvenile_plot <- levelplot(juvenile[,,i], main=paste("Iteration", i-1, "juvenile"))
    
    combined_plot <- grid.arrange(adult_plot, egg_diap_plot, egg_plot,juvenile_plot, nrow = 2)
  }
  
  if(gif_creation){
    if(i%%gif_frame==1){
      plot_filename <- sprintf("data/plots/plot_%03d.png", i)
      ggsave(plot_filename, plot=combined_plot, width=10, height=5)
      
      
      plot_files[[index_frame]] <- plot_filename
      index_frame=index_frame+1
      if(index_frame==2){ #doubling of the first picture for visualisation purposes
        plot_files[[index_frame]] <- plot_filename
        index_frame=index_frame+1
      }
    }
  }
}
dev.off()

if(gif_creation){
  print("Creating Gif file")
  # create gif (takes a lot of memory)
  image_list <- lapply(plot_files,image_read)
  images=image_join(image_list)
  animation <- image_animate(images, fps = 2.5) #here change speed of animation
  image_write(animation, "data/plots/Culex/animation_gif.gif")
  lapply(plot_files, file.remove)
}

nc_close(result_nc)

if(open_pdf){
  system(paste0('open "',path_pdf , '"'))
}




