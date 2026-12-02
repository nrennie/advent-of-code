
library(stringr)


# Data --------------------------------------------------------------------

input <- readLines("2026/data/input-02.txt")
input <- str_split_1(input, "")


# Part 1 ------------------------------------------------------------------

paths <- str_split_1(str_flatten(rep("roygbv", 2000)), pattern = "")

current <- 1
dist_diff <- 0
for (i in 1:length(input)) {
  pos <- str_which(paths, input[i])
  new_pos <- pos[pos > current][1]
  dist_diff <- dist_diff + (new_pos - current)
  current <- new_pos
}
dist_diff


# Part 2 ------------------------------------------------------------------

lvls <- str_split_1("roygbv", "")
lvls <- c(lvls[1], rev(lvls[-1]))

new_input <- input |> 
  factor(levels = lvls) |> 
  sort() |> 
  as.character() 

current <- 1
dist_diff <- 0
for (i in 1:length(new_input)) {
  pos <- str_which(paths, new_input[i])
  new_pos <- pos[pos > current][1]
  dist_diff <- dist_diff + (new_pos - current)
  current <- new_pos
}
dist_diff


