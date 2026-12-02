# Install Packeags
library(tidyverse)
library(readr)
library(dplyr)
library(fpp3)
library(ggplot2)

https://github.com/rbaros001/EC522_ForecastinProject_rbaros.git

setwd("/Users/reganbaros/EC522_ForecastingProject_rbaros")
energy_raw <- read_csv("data/owid-co2-data.csv")

# Clean Data
energy_clean <- energy_raw |>
  filter(country == "United States") |>
  filter(year >= "1990")

energy <- energy_clean |>
  select(country, year, co2)

energy |>
  as_tsibble(index = year, key = country) |>
  autoplot(co2) +
  labs(
    title = "CO2 Emissions in the United States",
    subtitle = "From 1990 to 2024",
    y = "CO2 emissions", 
    x = NULL) +
  theme_minimal()





