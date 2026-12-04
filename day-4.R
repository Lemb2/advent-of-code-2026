library(tidyverse)
library(here)

data <- read.csv(here("Inputs", "4-1.csv"), header = FALSE)

barcodes <- data$V1

find_min_instructions <- function(barcode) {
  
  breakdown <- tibble(letter = str_split(barcode, "")[[1]]) |>
    mutate(position = row_number()) |>
    filter(letter != "?")
  
  if (nrow(breakdown) == 0) {
    1
  } else {
  
  for (i in 1:max(breakdown$position)) {
    
    breakdown_test <- breakdown |>
      mutate(position = ((position - 1) %% i)+1) |>
      group_by(position) |>
      summarise(count = length(unique(letter)))
    
    if (max(breakdown_test$count) == 1) {
      output <- i
      break
    }
    
    
  }
  output
  }
}

s1 <- sum(map_dbl(barcodes, find_min_instructions))

longbarcode <- paste0(barcodes, collapse = "")

s2 <- find_min_instructions(longbarcode)
