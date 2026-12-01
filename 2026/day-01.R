
# Data --------------------------------------------------------------------

input <- readLines("2026/data/input-01.txt")


# Part 1 ------------------------------------------------------------------

top3 <- input |> 
  table() |> 
  sort(decreasing = TRUE) |> 
  head(3) |> 
  names() |> 
  as.numeric() 

top3[1] * top3[2] * top3[3]


# Part 2 ------------------------------------------------------------------

bottom3 <- input |> 
  table() |> 
  sort() |> 
  head(3) |> 
  names() |> 
  as.numeric() 

bottom3[1] * bottom3[2] * bottom3[3]

