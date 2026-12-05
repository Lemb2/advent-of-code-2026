library(tidyverse)
library(here)

data <- read.csv(here("Inputs", "5-1.csv"), header = FALSE)[[1]]

buttons <- str_split(data, " ")[[1]] |>
  str_remove_all("\\[|\\]")

use_button <- function(starting, instruction, char_lim = Inf) {
  
  if (instruction == "bksp") {
    output <- str_sub(as.character(starting), 1, -2)
    output <- ifelse(str_length(output) == 0, 0, as.integer(output))
  } else if (str_detect(instruction, ">")) {
    output <- as.integer(str_replace_all(as.character(starting), substring(instruction,1,1), substring(instruction,4,4)))
  } else if (str_detect(instruction, "\\*")) {
    output <- starting * as.integer(substring(instruction,2,2))
  } else if (str_detect(instruction, "/")) {
    output <- floor(starting / as.integer(substring(instruction,2,2)))
  } else if (instruction == "oct") {
    output <- as.integer(as.character(as.octmode(starting)))
  } else {
    output <- as.integer(str_c(as.character(starting), instruction))
  }
  
  output <- ifelse(str_length(output) > char_lim, starting, output)
  
  output
}

iterate_instructions <- function(inputs, instructions, char_lim = Inf) {
  
  output <- c()
  
  for (starting in inputs) {
    for (instruction in instructions) {
      output <- c(output, use_button(starting, instruction, char_lim))
    }
  }
  
  unique(output)
}

# Solve Part 1
p1_numbers <- c(0)
for (i in 1:3) {
  p1_numbers <- unique(c(p1_numbers, iterate_instructions(p1_numbers, buttons)))
}
s1 <- sum(p1_numbers)

# Solve Part 2
p2_numbers <- c(0)

new_p2_numbers <- p2_numbers
while (length(new_p2_numbers >0)) {
  test_p2_numbers <- iterate_instructions(new_p2_numbers, buttons, char_lim = 4)
  new_p2_numbers <- test_p2_numbers[!(test_p2_numbers %in% p2_numbers)]
  p2_numbers <- unique(c(p2_numbers, new_p2_numbers))
  print(length(p2_numbers))
}

s2 <- sum(p2_numbers)

