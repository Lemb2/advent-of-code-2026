library(tidyverse)
library(here)

data <- read.csv(here("Inputs", "3-1.csv"), header = FALSE) 

row_length <- str_length(data$V1[[1]])

grid <- data |>
  rename(state = V1) |>
  separate_rows(state, sep = "") |>
  filter(state != "") |>
  mutate(position = complex(real = (row_number() -1) %% row_length, imaginary = (row_number() - 1) %/% row_length))

trees <- grid$position[grid$state == "#"]

count_squares <- function(top_left, trees, rotate = FALSE) {

  output <- 0
  
  if (rotate == FALSE) {
    candidate_top_right_trees <- trees[Im(trees) == Im(top_left) & Re(trees) > Re(top_left)]
  } else {
    candidate_top_right_trees <- trees[Im(trees) >= Im(top_left) & Re(trees) > Re(top_left)]
  }
  
  for (candidate in candidate_top_right_trees) {
    re_distance <- Re(candidate) - Re(top_left)
    im_distance <- Im(candidate) - Im(top_left)
    corners <- c(top_left,
                 candidate,
                 top_left + complex(real = -im_distance, imaginary = re_distance),
                 candidate + complex(real = -im_distance, imaginary = re_distance)
                 )
    
    output <- ifelse(length(trees[trees %in% corners]) == 4, output + 1, output)
    
  }
  
  output
}

s1 <- sum(map_dbl(trees, count_squares, trees = trees, rotate = FALSE))
s2 <- sum(map_dbl(trees, count_squares, trees = trees, rotate = TRUE))
