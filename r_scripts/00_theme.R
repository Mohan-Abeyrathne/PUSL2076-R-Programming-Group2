library(ggplot2)
library(dplyr)

palette_churn <- c(No = "#0072B2", Yes = "#661777")  # colour-blind safe

theme_churn <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(plot.title = element_text(face = "bold"),
          plot.title.position = "plot",
          panel.grid.minor = element_blank(),
          legend.position = "top")
}
