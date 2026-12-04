library(tidyverse)
library(here)
library(readxl)


data <- read.csv(here("Inputs", "1-1.csv"), header = FALSE) |> rename(ID = "V1") 


p1 <- data |>
  group_by(ID) |>
  summarise(count = n()) |>
  arrange(desc(count))

s1 <- prod(head(p1$ID,3))

s2 <- prod(tail(p1$ID,3))
