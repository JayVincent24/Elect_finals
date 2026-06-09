install.packages("palmerpenguins")
install.packages("ggplot2")
install.packages("dplyr")

library(palmerpenguins)
library(ggplot2)
library(dplyr)

data("penguins")

penguins_clean <- penguins %>%
  filter(!is.na(flipper_length_mm), !is.na(bill_length_mm))

p2 <- ggplot(penguins_clean,
             aes(x = flipper_length_mm,
                 y = bill_length_mm,
                 color = species,
                 shape = island)) +
  geom_point(size = 2.5, alpha = 0.7) +          
  geom_smooth(method = "lm",
              aes(group = 1),
              color = "black",
              fill = "grey70",
              alpha = 0.2,
              se = TRUE) +
  scale_color_manual(values = c("Adelie"    = "#E07B54",
                                "Chinstrap" = "#5B84C4",
                                "Gentoo"    = "#52A788")) +
  labs(
    title    = "Flipper Length vs. Bill Length Across Species & Islands",
    subtitle = "Linear trend shows positive correlation",
    x = "Flipper Length (mm)",
    y = "Bill Length (mm)",
    color = "Species",
    shape = "Island"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold", size = 15)
  )

ggsave("penguin_correlation.png", plot = p2, width = 10, height = 7, dpi = 300)