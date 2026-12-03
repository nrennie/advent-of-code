
library(tidyverse)

# Data --------------------------------------------------------------------

input <- readLines("2026/data/input-03.txt")
input_tbl <- input |> 
  as_tibble() |> 
  mutate(value = str_split(value, "")) |> 
  unnest_wider(value, names_sep = "_")


# Part 1 ------------------------------------------------------------------

all_trees <- which(input_tbl == "#", arr.ind = TRUE)
max_size <- nrow(input_tbl)

check_square <- function(x, y, size) {
  # top left always # as starting point
  # top right
  if (x + size <= max_size) {
    tr <- input_tbl[[y, x + size]] == "#"
  } else {
    tr <- FALSE
  }

  # bottom right
  if (x + size <= max_size & y + size <= max_size) {
    br <- input_tbl[[y + size, x + size]] == "#"
  } else {
    br <- FALSE
  }
  
  # bottom left
  if (y + size <= max_size) {
    bl <- input_tbl[[y + size, x]] == "#"
  } else {
    bl <- FALSE
  }
  
  if (all(tr, br, bl)) {
    return(TRUE)
  } else {
    return(FALSE)
  }
  
}

check_all_squares <- function(x, y) {
  num_squares <- 0
  for (i in 1:max_size) {
    sq_i <- check_square(x, y, size = i)
    if (sq_i) {
      num_squares <- num_squares + 1
    }
  }
  return(num_squares)
}


is_square <- 0
for (i in 1:nrow(all_trees)) {
  tree_i <- check_all_squares(all_trees[i, "col"], all_trees[i, "row"])
  is_square <- is_square + tree_i
}
is_square



# Part 2 ------------------------------------------------------------------






