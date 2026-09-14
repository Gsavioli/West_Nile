#BACKGROUND---------------------------------------------------------------------
# Script:     Metadata_Analysis.R
# Author:     Giulia Savioli
# Date:       September 2026
# Description:
#   - Provide some plots and summary values for the results section based on the metadata
# <<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<

#importing modules
library(dplyr)
library(openxlsx)
library(ggplot2)

#setting working directory
setwd("C:/Users/gs20v219/Documents/1.PROJECTS/West Nile GitHub/West_Nile")

#1. Import metadata file----
metadata <- read.xlsx("output/05_metadata/metadata_commune.xlsx")

#2. Summary plots----

canton_box_plot <- function(df, 
                         group_var, 
                         value_var, 
                         title = "", 
                         x_label = NULL, 
                         y_label = NULL,
                         fill_color = "steelblue",
                         flip = FALSE) {
  
  # Default axis labels to the variable names if not supplied
  if (is.null(x_label)) x_label <- group_var
  if (is.null(y_label)) y_label <- value_var
  
  p <- ggplot(df, aes(x = .data[[group_var]], y = .data[[value_var]])) +
    geom_boxplot(fill = fill_color, alpha = 0.7, outlier.color = "red", outlier.alpha = 0.5) +
    labs(title = title,
         x = x_label,
         y = y_label) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
      axis.text.y = element_text(size = 10),
      axis.title = element_text(size = 12),
      plot.title = element_text(size = 14, face = "bold")
    )
  
  if (flip) {
    p <- p + coord_flip()
  }
  
  return(p)
}


plot_top_decile_by_canton <- function(df, 
                                      value_var, 
                                      group_var = "Canton_Name",
                                      top_pct = 0.10,
                                      title = NULL) {
  
  # Determine threshold for the top X% (based on value_var)
  threshold <- quantile(df[[value_var]], probs = 1 - top_pct, na.rm = TRUE)
  
  # Flag communes in the top decile
  df <- df %>%
    mutate(in_top = .data[[value_var]] >= threshold)
  
  # Summary: count and proportion per canton
  summary_df <- df %>%
    group_by(.data[[group_var]]) %>%
    summarise(
      n_total = n(),
      n_top = sum(in_top),
      pct_of_canton = n_top / n_total * 100,       # % of THIS canton's communes in top decile
      .groups = "drop"
    ) %>%
    filter(n_top > 0) %>%                           # drop cantons with zero representation
    arrange(desc(n_top))
  
  # Also compute each canton's share of the overall top-decile group
  total_top <- sum(summary_df$n_top)
  summary_df <- summary_df %>%
    mutate(pct_of_top_group = n_top / total_top * 100)
  
  if (is.null(title)) {
    title <- paste0("Communes in top ", top_pct * 100, "% (", value_var, ") by canton")
  }
  
  # Plot: raw counts, ordered descending
  p1 <- ggplot(summary_df, aes(x = reorder(.data[[group_var]], n_top), y = n_top)) +
    geom_col(fill = "firebrick", alpha = 0.8) +
    geom_text(aes(label = n_top), hjust = -0.2, size = 3.5) +
    coord_flip() +
    labs(title = title,
         x = "Canton",
         y = paste0("Number of communes in top ", top_pct * 100, "%")) +
    theme_minimal() +
    theme(
      axis.text = element_text(size = 10),
      axis.title = element_text(size = 12),
      plot.title = element_text(size = 13, face = "bold")
    )
  
  # Plot percentage of canton in top 10%
  
  p2 <- ggplot(summary_df, aes(x = reorder(.data[[group_var]], pct_of_canton), y = pct_of_canton)) +
    geom_col(fill = "firebrick", alpha = 0.8) +
    geom_text(aes(label = paste0(sprintf("%.2f", pct_of_canton), "%")), hjust = -0.2, size = 3.5) +
    coord_flip() +
    labs(title = title,
         x = "Canton",
         y = paste0("Percentage of municipalities per canton in the top ", top_pct * 100, "%")) +
    theme_minimal() +
    theme(
      axis.text = element_text(size = 10),
      axis.title = element_text(size = 12),
      plot.title = element_text(size = 13, face = "bold")
    )
  
  return(list(plot1 = p1, plot2 = p2, summary = summary_df, threshold = threshold))
}


canton_suitability_boxplot <- canton_box_plot(metadata,
                                           group_var = "Canton_Name", 
                                           value_var = "R0_days_04_23", 
                                           title = "", 
                                           x_label = NULL, 
                                           y_label = NULL,
                                           fill_color = "steelblue",
                                           flip = FALSE)
canton_suitability_boxplot


cantons_in_top_10perc_suitability <- plot_top_decile_by_canton(metadata, 
                                                               value_var = "R0_days_04_23", 
                                                               group_var = "Canton_Name",
                                                               top_pct = 0.10,
                                                               title = NULL)
cantons_in_top_10perc_suitability

ft <- flextable(cantons_in_top_10perc_suitability$summary) %>%
  set_header_labels(
    Canton_Name = "Canton",
    n_total = "Municipalities (n)",
    n_top = "Municipalities in Top 10% (n)",
    pct_of_canton  = "Percentage of municipalities in Canton (%)",
    pct_of_top_group = "Percentage of municipalities in Top 10% (%)"
  ) %>%
  colformat_double(j = c("pct_of_canton", "pct_of_top_group"), digits = 1) %>%
  autofit()

ft
save_as_docx(ft, path = "output/05_metadata/rankings_summary_table.docx")
