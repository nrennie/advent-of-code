library(tidyverse)

# Data --------------------------------------------------------------------

input <- readLines("2026/data/input-03.txt")
input_tbl <- input |>
  as_tibble() |>
  mutate(value = str_split(value, "")) |>
  unnest_wider(value, names_sep = "_") |>
  mutate(y = row_number()) |>
  pivot_longer(-y, names_to = "x") |>
  mutate(x = parse_number(x))


# Plot --------------------------------------------------------------------

ggplot() +
  geom_raster(
    data = input_tbl,
    mapping = aes(x = x, y = y, fill = value)
  ) +
  scale_y_reverse() +
  scale_fill_manual(
    values = c("#74A94C", "#140A00")
  ) +
  coord_cartesian(expand = FALSE) +
  theme_void() +
  theme(
    legend.position = "none",
  )

ggsave(file.path("2026", "viz", paste0("day_03", ".png")),
  height = 4, width = 4
)
