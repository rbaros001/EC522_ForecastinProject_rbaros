# Install Packeags
library(tidyverse)
library(readr)
library(dplyr)
library(fpp3)
library(ggplot2)
library(tsibble)
library(fable)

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

# Convert year to index
energy <- energy |>
  as_tsibble(index = year)

# ============================================================== #
# === A. FORECASTING PROBLEM, DATA, AND EXPLORATORY ANALYSIS === #
# ============================================================== #

# ================= # 
# === B. MODELS === #
# ================= #  

# B.1 BENCHMARK 
fit <- energy |>
  model(
    mean = MEAN(co2),
    naive = NAIVE(co2),
    drift = RW(co2 ~ drift()),
    tslm = TSLM(co2 ~ trend())
  )

  # mean = 155867
  # naive = 31225 
  # drift = 31225 
  # tslm = 137733, R^2 = 0.142, adj R^2 = 0.116

  # Out of sample forecast (training sample)
train <- energy |> filter(year <= max(year) - 3)

fit_train <- train |>
  model(
    mean  = MEAN(co2),
    naive = NAIVE(co2),
    drift = RW(co2 ~ drift()), # PRIMARY MODEL 
    tslm  = TSLM(co2 ~ trend()),
    arima = ARIMA(co2),
    ets   = ETS(co2)
  )

fit_train |>
  forecast(h = 3) |>
  accuracy(energy)

  # mean = 139571 
  # naive = 33712 
  # drift = 33712
  # tslm = 137555, R^2 = 0.0462
  # ARIMA = 28139
  # ETS = 33092 

# B.2 UNIVARIATE MODEL 
energy_fit <- energy |>
  model(arima = ARIMA(co2),
        ets   = ETS(co2))

energy_fit |> select(arima) |> report()
energy_fit |> select(ets) |> report()


energy_fit |> select(arima) |> gg_tsresiduals()
energy_fit |>
  select(arima) |>
  augment() |>
  features(.innov, ljung_box, lag = 10, dof = 3)
  # lb_stat = 3.52, lm_pvalue = 0.833

# B.3 MODEL USING INFORATION BEYOND THE TARGET'S OWN HISTORY 
# B.4 MODEL OF CHOICE 

# C. TIME-SERIES CROSS-VALIDATION EVALUATION 

# D. FINAL FORECAST 

