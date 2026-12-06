library(tidyverse)
library(here)
library(stringi)

data <- read.csv(here("Inputs", "6-1.csv"), header = FALSE)

expand_map <- function(map) {
  first_number <- sub("-.*", "", map)
  str_replace_all(map, ",", paste0(",", first_number, "-", collapse = ""))
}

maps <- data |>
  rename(map = V1) |>
  mutate(map = map_chr(map, expand_map)) |>
  separate_rows(map, sep = ",") |>
  mutate(start = as.integer(sub("-.*", "", map)), end = as.integer(sub(".*-", "", map))) |> select(start, end)

maps <- maps |> rbind(maps |> rename(start = end, end = start))


find_neighbours <- function(numbers, maps) {
  maps |> filter(start %in% numbers) |> pull(end) |> unique()
}


find_n_neighbours <- function(numbers, maps, n) {
  
  neighbours <- numbers
  new_neighbours <- numbers
  
  for (i in 1:n) {
    test_neighbours <- find_neighbours(new_neighbours, maps)
    new_neighbours <- test_neighbours[!(test_neighbours %in% neighbours)]
    neighbours <- c(neighbours, new_neighbours)
  }
  neighbours[!(neighbours %in% numbers)]
}


count_n_neighbours2 <- function(numbers, maps, n) {
  
  length(find_n_neighbours(numbers, maps, n))
}

count_n_neighbours <- function(numbers, maps, n) {
  
  neighbours <- numbers
  new_neighbours <- numbers
  
  for (i in 1:n) {
    test_neighbours <- find_neighbours(new_neighbours, maps)
    new_neighbours <- test_neighbours[!(test_neighbours %in% neighbours)]
    neighbours <- c(neighbours, new_neighbours)
  }
  length(neighbours[!(neighbours %in% numbers)])
}



max_number <- max(maps$start)
s1 <- 1:max_number
n <- 1

while (TRUE) {
  print(n)
  s1 <- tibble(candidate = s1) |>
    mutate(num_n_neighbours = map_dbl(candidate, count_n_neighbours, maps = maps, n = n)) |>
    filter(num_n_neighbours == max(num_n_neighbours)) |>
    pull(candidate)
  
  print(length(s1))
  if (length(s1) == 1) {
    break
  }
  n <- n + 1
}



#-----------------------
# Part 2
#-----------------------


find_taxi_cab_distance <- function(start, end, maps) {
  
  n <- 1
  
  while (TRUE) {
    n_neighbours <- find_n_neighbours(start, maps, n)
    if (end %in% n_neighbours) {
      break
    }
    n <- n + 1
  }
  n
}


grid <- expand.grid(1:max_number, 1:max_number) |>
  mutate(position = complex(real = Var1, imaginary = Var2)) |>
  select(position)

coordinates <- c(complex(real = "real 1", imaginary = "imaginary 1"), 
                 complex(real = "real 2", imaginary = "imaginary 2"), 
                 complex(real = "real 3", imaginary = "imaginary 3"))

filter_grid_by_taxi_cab_distance <- function(grid, coordinate, distance) {
  grid |>
    filter(abs(Re(position - coordinate)) + abs(Im(position - coordinate)) == distance )
}

taxi_cabs_2026 <- map_dbl(1:3, find_taxi_cab_distance, end = 2026, maps = maps)


s2_2026_candidates <- filter_grid_by_taxi_cab_distance(grid, coordinate = coordinates[[1]], taxi_cabs_2026[[1]]) |>
  filter_grid_by_taxi_cab_distance(coordinate = coordinates[[2]], taxi_cabs_2026[[2]]) |>
  filter_grid_by_taxi_cab_distance(coordinate = coordinates[[3]], taxi_cabs_2026[[3]]) |>
  mutate(d1 = abs(Re(position - coordinates[[1]])) + abs(Im(position - coordinates[[1]])),
         d2 = abs(Re(position - coordinates[[2]])) + abs(Im(position - coordinates[[2]])),
         d3 = abs(Re(position - coordinates[[3]])) + abs(Im(position - coordinates[[3]])))

# The above produces some candidates, we can narrow it down by finding candidates for a number n next to 2026
# These candidates must be n from our 2026 candidate, this allows us to narrow down candidates
# They must have an n distance pair with a candidate for the number n next to 2026

for (n in 1:15) {

  neighboursn <- find_n_neighbours(2026, maps, n)
  neighboursn_1 <- find_n_neighbours(2026, maps, n-1)
  neighboursn <- neighboursn[!(neighboursn %in% neighboursn_1)]
  
  for (neighbour in neighboursn) {
    
  
  
  taxi_cabs_neighbour <- map_dbl(1:3, find_taxi_cab_distance, end = neighbour, maps = maps)
  
  
  s2_neighbour_candidates <- filter_grid_by_taxi_cab_distance(grid, coordinate = coordinates[[1]], taxi_cabs_neighbour[[1]]) |>
    filter_grid_by_taxi_cab_distance(coordinate = coordinates[[2]], taxi_cabs_neighbour[[2]]) |>
    filter_grid_by_taxi_cab_distance(coordinate = coordinates[[3]], taxi_cabs_neighbour[[3]]) |>
    mutate(d1 = abs(Re(position - coordinates[[1]])) + abs(Im(position - coordinates[[1]])),
           d2 = abs(Re(position - coordinates[[2]])) + abs(Im(position - coordinates[[2]])),
           d3 = abs(Re(position - coordinates[[3]])) + abs(Im(position - coordinates[[3]])))
  
  narrowing_down <- expand.grid(s2_2026_candidates$position,
                                s2_neighbour_candidates$position) |>
    rename(p2026 = Var1, pneighbour = Var2) |>
    mutate(d = abs(Re(p2026 - pneighbour)) + abs(Im(p2026 - pneighbour))) |>
    filter(d == n)
  
  print(length(unique(narrowing_down$p2026)))
  
  print(unique(narrowing_down$p2026))
  
  if (length(unique(narrowing_down$p2026)) == 1) {
    break
  }
  
  }

  if (length(unique(narrowing_down$p2026)) == 1) {
    print(narrowing_down$p2026[[1]])
    break
  }
  
}




