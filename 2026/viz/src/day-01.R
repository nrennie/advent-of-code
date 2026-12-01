
library(spiralize)


# Data --------------------------------------------------------------------

input <- readLines("2026/data/input-01.txt")


# Wrangling ---------------------------------------------------------------

plot_data <- data.frame(
  x = 1:length(input),
  y = as.numeric(input)
)


# Plot --------------------------------------------------------------------

png(
  filename = file.path("2026", "viz", paste0("day_01", ".png")),
  bg = "white",
  height = 4, width = 4, units = "in", res = 300
)
spiral_initialize(xlim = c(1, nrow(plot_data)), polar_lines_gp = gpar(col = "white", lty = 3))
spiral_track(ylim = c(0, 1), background_gp = gpar(col = NA, fill = "grey90"))
spiral_rect(
  xleft = plot_data$x,
  xright = plot_data$x + 1,
  ybottom = 0,
  ytop = 1,
  gp = gpar(fill = plot_data$y, col = plot_data$y)
)
grid.text("Advent of Code 2026\nDay 1", 0.15, -0.5, default.units = "native",
          gp = gpar(fontfamily = "mono", fontsize = 6))
dev.off()
