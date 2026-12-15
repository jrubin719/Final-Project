#install.packages(c("tidyverse","tidymodels","glmnet"))

library(tidyverse)
library(tidymodels)
library(glmnet)
library(sf)

# copied straight from predictive models (to load the same data in exactly as is)

# load data in
model_data <- read_csv("Data/precinct_data_for_model.csv")

# remove unneeded columns and factor election types so it doesn't error when running models
# also add off year indicator
model_data <- model_data |> 
  select(-c(idyear,nameyear,early_voting_excuse_req,mail_excuse_req,prev_election_type)) |>
  mutate(
    election_type = factor(election_type, levels = c("President","Governor","Senate Midterm","Legislative Only")),
    off_year = if_else(YEAR %in% c(2017,2019,2021),1,0)
  ) |>
  filter(turnout > 0)

# set seed so it's reproducible
set.seed(12340000)

# split the data
train <- model_data |> filter(YEAR < 2021)
test <- model_data |> filter(YEAR == 2021)

# get the workflow from saved file
final_wf <- readRDS("Data/elastic_net_final_wf.rds")

# get a final fit based on all the training data
final_fit <- final_wf |> fit(train)

# get predictions on test data (2021)
pred <- bind_cols(test, predict(final_fit, test))

pred |> rmse(truth = turnout, estimate = .pred)
pred |> mae(truth = turnout, estimate = .pred)

# looking at yearly turnout values

model_data |>
  group_by(YEAR) |>
  summarize(
    min = min(turnout, na.rm = TRUE),
    qrt1 = quantile(turnout, 0.25, na.rm = TRUE),
    median = median(turnout, na.rm = TRUE),
    mean = mean(turnout, na.rm = TRUE),
    qrt3 = quantile(turnout, 0.75, na.rm = TRUE),
    max = max(turnout, na.rm = TRUE)
  )

# mapping precincts based on error in turnout

shape_data <- read_sf("Data/precinct_data_for_model.shp") |>
  filter(YEAR == 2021) |>
  select(PRECINCT_I) |>
  mutate(PRECINCT_I = as.character(PRECINCT_I)) |>
  st_transform(4326)

precinct_data <- shape_data |>
  inner_join(pred |> mutate(PRECINCT_I = as.character(PRECINCT_I)), by = "PRECINCT_I") |>
  filter(turnout > 0) |>
  mutate(
    error = .pred - turnout,
    pct_error = error / turnout,
  )

st_write(precinct_data, "Data/precinct_data_for_dashboard.shp", append = FALSE)
