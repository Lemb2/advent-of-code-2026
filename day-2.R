library(tidyverse)
library(here)
library(readxl)

data <- read.csv(here("Inputs", "2-1.csv"), header = FALSE)[[1]] 

rank_mapping <- tibble(position = c("r", "o", "y", "g", "b", "v")) |>
  mutate(rank = row_number())

transition_distances <- expand.grid(rank_mapping$position,rank_mapping$position) |>
  rename(start = Var1, end = Var2) |>
  left_join(rank_mapping, by = join_by(start == position)) |>
  rename(rank_s = rank) |>
  left_join(rank_mapping, by = join_by(end == position)) |>
  rename(rank_e = rank) |>
  mutate(distance = rank_e - rank_s) |>
  mutate(distance = ifelse(distance <= 0, distance+6, distance)) |>
  select(start, end, distance)

instructions <- tibble(start = c("r",str_split(data, "")[[1]])) |>
  mutate(end = lead(start)) |>
  head(-1) |>
  left_join(transition_distances, by = join_by(start == start, end == end))

s1 <- sum(instructions$distance)

#------------------------------------
# Part 2
#------------------------------------


path_vector <- str_split(data, "")[[1]]

remaining_instructions <- path_vector

s2_path <- c("r")
current_position <- "r"

while (length(remaining_instructions)>0) {
  
  distances <- filter(transition_distances, start == current_position) |>
    select(end, distance) |>
    filter(end %in% remaining_instructions) |>
    arrange(desc(distance))
  
  current_position <- distances$end[[1]]
  s2_path <- c(s2_path, current_position)
  remaining_instructions <- remaining_instructions[-match(current_position, remaining_instructions)]
  
}

s2_instructions <- tibble(start = s2_path) |>
  mutate(end = lead(start)) |>
  head(-1) |>
  left_join(transition_distances, by = join_by(start == start, end == end))

s2 <- sum(s2_instructions$distance)
