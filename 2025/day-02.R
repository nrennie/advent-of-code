
library(tidyverse)
library(usefunc)


# Data --------------------------------------------------------------------

input <- read.csv("2025/data/input-02.txt", header = F)
input_df <- input |> 
  as_tibble() |> 
  pivot_longer(everything()) |> 
  select(value) |> 
  separate_wider_delim(value, delim = "-", names = c("start", "end"))


# Part 1 ------------------------------------------------------------------

is_invalid <- function(x) {
  new_x <- as.character(x)
  n_x <- nchar(new_x) 
  if (is_odd(n_x)) {
    return(FALSE)
  } else {
    x_s <- str_split_1(new_x, "")
    output <- str_flatten(x_s[1:(n_x/2)]) == str_flatten(x_s[(n_x/2 + 1):n_x])
    return(output)
  }
}

invalid_ids <- list()
for (i in 1:nrow(input_df)) {
  ids_to_check <- seq(input_df$start[i], input_df$end[i])
  new_invalid_ids <- ids_to_check[sapply(ids_to_check, is_invalid)]
  if (length(new_invalid_ids) > 0) {
    invalid_ids[[i]] <- new_invalid_ids
  } else {
    invalid_ids[[i]] <- 0
  }
}

sum(unlist(invalid_ids))



# Part 2 ------------------------------------------------------------------

# max length of string
max_n <- input_df$end |> nchar() |> max()
# only need to check prime numbers up to max_n (10)
# repeats of 1, 2, 3, 5

is_invalid <- function(x) {
  new_x <- as.character(x)
  n_x <- nchar(new_x)
  x_s <- str_split_1(new_x, "")
  
  if (n_x == 1) {
    return(FALSE)
  }
  
  # are all the same
  if (all(x_s == x_s[1])) {
    return(TRUE)
  }
  
  # only check if nchar > 1 and prime 
  if (n_x %in% c(2, 3, 5, 7)) {
    return(FALSE)
  }
  
  # if length 4, 8, 6, 10 check if first half == second half
  if (n_x %in% c(4, 6, 8, 10)) {
    if (str_flatten(x_s[1:(n_x/2)]) == str_flatten(x_s[(n_x/2 + 1):n_x])) {
      return(TRUE)
    } else {
      # if length 6 check if first 2 equal second / last two
      if (n_x == 6) {
        if (str_flatten(rep(x_s[1:2], 3)) == new_x) {
          return(TRUE)
        } else {
          return(FALSE)
        }
      }
      # if length 10 check if first 2 equal to other pairs
      if (n_x == 10) {
        if (str_flatten(rep(x_s[1:2], 5)) == new_x) {
          return(TRUE)
        } else {
          return(FALSE)
        }
      }
      return(FALSE)
    }
  }
  
  # if length 9 check if first 3 equal to others
  if (n_x == 9) {
    if (str_flatten(rep(x_s[1:3], 3)) == new_x) {
      return(TRUE)
    } else {
      return(FALSE)
    }
  }

}

invalid_ids <- list()
for (i in 1:nrow(input_df)) {
  ids_to_check <- seq(input_df$start[i], input_df$end[i])
  vals <- sapply(ids_to_check, is_invalid)
  new_invalid_ids <- ids_to_check[vals]
  if (length(new_invalid_ids) > 0) {
    invalid_ids[[i]] <- new_invalid_ids
  } else {
    invalid_ids[[i]] <- 0
  }
}
sum(unlist(invalid_ids))

