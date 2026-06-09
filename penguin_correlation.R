library(ggplot2)      
library(dplyr)      
library(palmerpenguins) 


penguins_clean <- penguins %>%
  filter(
    !is.na(flipper_length_mm),
    !is.na(bill_length_mm),
    !is.na(species),
    !is.na(island)
  )


cat("Rows after removing NAs:", nrow(penguins_clean), "\n")
cat("Species present:", levels(penguins_clean$species), "\n")
cat("Islands present:", levels(penguins_clean$island), "\n")


penguin_plot <- ggplot(
    data    = penguins_clean,
    mapping = aes(
      x     = bill_length_mm,      
      y     = flipper_length_mm,   
      color = species,           
      shape = island               
    )
  ) +


  geom_point(
    size  = 3,    
    alpha = 0.80  
  ) +


  geom_smooth(
    mapping = aes(
      x = bill_length_mm,
      y = flipper_length_mm
    ),
    method    = "lm",         
    formula   = y ~ x,
    inherit.aes = FALSE,       
    color     = "#2c3e50",    
    fill      = "#95a5a6",     
    alpha     = 0.25,        
    linewidth = 1.2,
    se        = TRUE         
  ) +

 
  scale_color_manual(
    values = c(
      "Adelie"    = "#E76F51",  
      "Chinstrap" = "#2A9D8F",   
      "Gentoo"    = "#457B9D"    
    )
  ) +

  
  scale_shape_manual(
    values = c(
      "Biscoe"    = 16,   
      "Dream"     = 17,  
      "Torgersen" = 15    
    )
  ) +

  
  labs(
    title    = "Flipper Length vs. Bill Length in Palmer Penguins",
    subtitle = "Positive biometric correlation across three species and islands\nLinear trend with 95% standard error band",
    x        = "Bill Length (mm)",
    y        = "Flipper Length (mm)",
    color    = "Species",
    shape    = "Island",
    caption  = "Data: palmerpenguins package | Method: lm (geom_smooth)"
  ) +


  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold", size = 15, margin = margin(b = 6)),
    plot.subtitle    = element_text(color = "grey40", size = 10, margin = margin(b = 12)),
    plot.caption     = element_text(color = "grey55", size = 8),
    legend.position  = "right",
    legend.title     = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey90")
  )


print(penguin_plot)


cat("\nPlot rendered successfully.\n")


ggsave("penguin_plot.png", plot = penguin_plot, width = 9, height = 6, dpi = 300)