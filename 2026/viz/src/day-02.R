
library(stringr)
library(dplyr)
library(spiralize)
library(rcartocolor)


# Data --------------------------------------------------------------------

input <- readLines("2026/data/input-02.txt")
input <- str_split_1(input, "")


# Wrangling ---------------------------------------------------------------

all_cols <- rcartocolor::carto_pal(12, "Prism")
plot_data <- data.frame(
  x = 1:length(input),
  y = rep(0, length(input)),
  value = input
) |> 
  mutate(
    col = case_when(
      value == "r" ~ all_cols[8],
      value == "o" ~ all_cols[7],
      value == "y" ~ all_cols[6],
      value == "g" ~ all_cols[5],
      value == "b" ~ all_cols[3],
      value == "i" ~ all_cols[2],
      value == "v" ~ all_cols[1],
    )
  ) |> 
  mutate(
    y = case_when(
      value == "r" ~ 0,
      value == "o" ~ 1,
      value == "y" ~ 2,
      value == "g" ~ 3,
      value == "b" ~ 4,
      value == "i" ~ 5,
      value == "v" ~ 6,
    )
  )


# Plot --------------------------------------------------------------------

png(
  filename = file.path("2026", "viz", paste0("day_02", ".png")),
  bg = "#052039",
  height = 4, width = 4, units = "in", res = 300
)
spiral_initialize(xlim = c(1, nrow(plot_data)), polar_lines_gp = gpar(col = "#052039", lty = 3),
                  start = 90 + (360 * 2),
                  end = 90 + (360 * 10),
                  scale_by = "curve_length")
spiral_track(ylim = c(-0.1, 6.1), height = 0.95,
             background_gp = gpar(col = NA, fill = "#052039"))
spiral_points(
  x = plot_data$x,
  y = plot_data$y,
  pch = 21,
  size = unit(0.4, "char"),
  gp = gpar(fill = plot_data$col, col = plot_data$col)
)
grid.text("Advent of Code 2026\nDay 2", 0.15, -0.5, default.units = "native",
          gp = gpar(fontfamily = "mono", fontsize = 6, col = "white"))
dev.off()


