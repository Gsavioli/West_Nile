#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Script:     Sensitivity Analysis of R0 
# Authors:    Lilian Goepp, Giulia Savioli, Reda Zahri
# Date:       October 2025
# Description:
#   - perform sensitivity analysis on the R0 model in two parts:
#         1. R0_psi
#         2. sqrt(M/B)
#   - see the 01_R0_Summary_Function script for info on how the R0 equation is 
#     separated into these two parts.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#(0) Initialisation----

library(tidyr)
library(ggplot2)
library(dplyr)

#set working directory to project folder
setwd("C:/Users/gs20v219/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

#source external functions for loading data, computing R0, summarizing and plotting
source("scripts/00_utils/02_R0_Summary_Function.R")

#set appropriate paths
output_dir <- "output/06_sensitivity_analysis/"

#(1) Sensitivity Analysis----

##Temperature----
#first, we apply the function using a range of temperature values, with M and B
#remaining constant , such that M/B = 1 (i.e. applying the function only to R0_psi)

#create a vector of temperatures to be modelled
temp_vec <- seq(0,40,0.01)

#apply the R0 function to this vector, setting your constants pb = 0.81 and rb= 0.19
#(as defined in Di Pol et al.)
sens_temp_R0_psi <- calc_R0_psi(temp_vec, 0.81, 0.19)

#view the plot
plot(sens_temp_R0_psi~temp_vec)

# Create a data frame 
df <- data.frame(
  temperature = temp_vec,
  R0 = sens_temp_R0_psi
)

# Basic scatter plot
sens_R0_psi_plot <- ggplot(df, aes(x = temperature, y = R0)) +
  geom_point() +              # for points
  geom_line() +               # if you want a line connecting points
  labs(title = "R0 as a function of temperature.\n (Mosquito-bird ratio constant, equal to 1)", x = "Temperature", y = "R0") +
  theme(
    text = element_text(size = 16),          # all text
    axis.text = element_text(size = 14),     # axis tick labels
    axis.title = element_text(size = 16),    # axis titles
    plot.title = element_text(size = 18),    # plot title
    legend.text = element_text(size = 14),   # legend text
    legend.title = element_text(size = 16)   # legend title
  )

#save plot
ggsave(
  filename = "Sensitivty_R0_psi_constant_MtoB.png",
  plot = sens_R0_psi_plot,
  path = output_dir,
  width = 6,                  # Optional: set width
  height = 4,                 # Optional: set height
  dpi = 300                   # Optional: set resolution
)

##M/B ratio----
#Then, we investigate the effect of different Mosquito-Bird ratios on R0

#set different M/B ratios to be analysed
ratio_MtoB <- c(0.1, 0.2, 1,(seq(5, 20, 5)))

#create a Dataframe, for the results of the R0 equation as a function of 
#temperature, using different M/B ratios. 
df_ratio <- data.frame(lapply(ratio_MtoB,function(x)sqrt(x)*sens_temp_R0_psi))

#the names of the columns should be the M/B ratio used to generate each column
names(df_ratio)=ratio_MtoB
df_ratio$temp=temp_vec


#Create line plot

# Convert df_ratio to a long-format dataframe, allowing plotting of multiple
# lines on the same plot.
df_ratio_lon=pivot_longer(df_ratio,cols = -temp)

# Ensure the column names are factors with levels like the original ratio_MtoB
#values (as characters). In this way, we keep the correct order of
#the columns, which will make the plot easier to interpret, below.

df_ratio_lon$name <- factor(df_ratio_lon$name, levels = as.character(ratio_MtoB))

#create plot:

#create a Colour-blind friendly palette
cbPalette <- c("#000000", "#E69F00", "#56B4E9", "#009E73", "purple", "#0072B2", "#D55E00", "#CC79A7")

#To place a value label on each line, find max value per line and the corresponding temp
label_points <- df_ratio_lon %>%
  group_by(name) %>%
  filter(value == max(value)) %>%
  slice_tail(n = 1)  # in case of ties, pick last point for clarity

sens_MtoB_plot <- ggplot(df_ratio_lon,aes(x=temp,y=value,color=name)) + 
  geom_line(linewidth = 1) +
  labs(x = "Temperature (°C)", y = expression(R[0]~"Value")) +
  labs(color = "M/B Ratio") +
  scale_colour_manual(values = cbPalette)+
  guides(color = guide_legend(reverse = TRUE)) + #so that the legend is in descending order, corresponding to the plot.
  scale_x_continuous(limits = c(0, max(df_ratio_lon$temp)), expand = expansion(mult = c(0, 0.05))) +
  scale_y_continuous(breaks = seq(0, ceiling(max(df_ratio_lon$value)), by = 2), 
                     limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  #geom_text(data = label_points, aes(label = paste0("M/B=", name)), hjust = -1, vjust = -0.5, size = 6, show.legend = FALSE) + #if you want the labels to be directly above each line in the plot
  
  theme_minimal()+
  theme(
    legend.position = "right",
    legend.key.size = unit(1.5, "cm"),      # makes legend keys longer/taller
    legend.key.height = unit(1.2, "cm"),    # increases vertical length
    legend.key.width = unit(0.8, "cm"),     # adjusts horizontal width
    legend.text = element_text(size = 18),  # bigger text
    legend.title = element_text(size = 18), # bigger title
    legend.spacing.y = unit(0.3, "cm")) +   # more space between items) + #(to remove the legend if you want)  

  theme(
    axis.title = element_text(size = 18),     # Axis labels
    plot.title = element_text(size = 20, hjust = 0.5),  # Centered title
    axis.text = element_text(size = 18),       # Axis tick numbers
    # Remove grid, add axis lines
    panel.grid = element_blank(),           # No grid lines
    axis.line = element_line(colour = "black", linewidth = 0.5)  # Black x/y axis lines
  ) +
  
  # Landscape aspect ratio (width:height)
  coord_cartesian(clip = "off") +
  theme(aspect.ratio = 1.5)  # Taller = more portrait, smaller = more landscape
  
  
#save plot
ggsave(
  filename = "Sensitivty_R0_MtoB_ratio.png",
  plot = sens_MtoB_plot,
  path = output_dir,
  width = 6,                  # Optional: set width
  height = 8,                 # Optional: set height
  dpi = 300                   # Optional: set resolution
)

#(2) Max R0 Temp----
#Finding the temperature at which R0 is maximum
#First, insert the M/B ratio you are interested in
MtoB_ratio <- 1

# Filter rows for that M/B ratio and find the row with max value for R0
max_row <- df_ratio_lon %>%
  filter(name == MtoB_ratio) %>%
  slice(which.max(value))

# Extract the max value for R0 and corresponding temp
max_value <- max_row$value
max_value
temp_at_max <- max_row$temp
temp_at_max

#Finding the values where R0 is 0
# Subset rows where value > 0
nonzero_rows <- df_ratio_lon$value > 0

# Find minimum temp where value > 0
min_temp_nonzero <- min(df_ratio_lon$temp[nonzero_rows])

# Find maximum temp where value > 0
max_temp_nonzero <- max(df_ratio_lon$temp[nonzero_rows])

# Output results
cat("Value is zero below temp =", min_temp_nonzero, "and above temp =", max_temp_nonzero, "\n")

#(3) Threshold M/B----
#(R0_psi at temp 26.42°C)*(sqrt(M/B)) = 1, therefore, we solve ot find: 1/R0_psi at 26.42°C

threshold_MB_ration <- (1/calc_R0_psi(temp_at_max, 0.81, 0.19))^2
threshold_MB_ration