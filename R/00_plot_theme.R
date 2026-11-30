custom_theme = function() {
  theme_minimal(base_size = 15) +  # Set the base font size
    theme(
      text = element_text(family = "Arial", color = "black"), # Set text font and color
      axis.title = element_text(size = 14), # Axis title size
      axis.text = element_text(size = 14),  # Axis text size
      legend.position = "right",           # Position of the legend
      legend.title = element_text(size = 14), # Legend title size
      legend.text = element_text(size = 14,angle = 0),  # Legend text size
      plot.title = element_text(size = 16, face = "bold", hjust = 0.5), # Plot title style
      plot.subtitle = element_text(size = 14, face = "italic", hjust = 0.5), # Plot subtitle style
      plot.caption = element_text(size = 10, face = "italic", hjust = 1), # Plot caption style
      plot.margin = margin(10, 10, 10, 10)  # Margins around the plot
    )
}
