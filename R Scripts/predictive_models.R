#install.packages(c("tidyverse","tidymodels","glmnet"))

library(tidyverse)
library(tidymodels)
library(glmnet)

# in hindsight, it would have been better to put some of the duplicative code in a function, but it's too late now

# load data in
model_data <- read_csv("Data/precinct_data_for_model.csv")

### Splitting and folding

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

# training set 1
# trained on all years before prediction year, assessed on 2018, 2019, and 2020 via three folds
# can only use on/off year election types

# manually create three re-sampling folds
fold_2018 <- make_splits(
  list(
    analysis = which(train$YEAR %in% 2016:2017),
    assessment = which(train$YEAR == 2018)),
  data = train
)
fold_2019 <- make_splits(
  list(
    analysis = which(train$YEAR %in% 2016:2018),
    assessment = which(train$YEAR == 2019)),
  data = train
)
fold_2020 <- make_splits(
  list(
    analysis = which(train$YEAR %in% 2016:2019),
    assessment = which(train$YEAR == 2020)),
  data = train
)

folds_on_off <- manual_rset(
  splits = list(fold_2018, fold_2019, fold_2020),
  ids = c("Assess_2018", "Assess_2019", "Assess_2020")
)

# training set 2
# trained on 2016-2019, assessed on 2020 only (no resampling)
# uses all four election types

folds_elec_type <- manual_rset(list(fold_2020), ids = "Assess_2020")

# set the recipes up
# see page for explanations
on_off_model_rec <- recipe(formula = turnout ~ ., data = train) |>
  update_role(PRECINCT_I,PRECINCT, LOCALIT, YEAR, new_role = "ids") |>
  step_rm(election_type) |>
  step_impute_median(prev_med_hh_inc_est) |>
  step_dummy(all_nominal_predictors()) |>
  step_interact(terms = ~ prev_turnout:off_year + prev_relative_turnout:off_year) |>
  step_normalize(all_numeric_predictors())

elec_type_model_rec <- recipe(formula = turnout ~ ., data = train) |>
  update_role(PRECINCT_I,PRECINCT, LOCALIT, YEAR, new_role = "ids") |>
  step_rm(off_year) |>
  step_impute_median(prev_med_hh_inc_est) |>
  step_dummy(all_nominal_predictors()) |>
  step_interact(terms = ~ prev_turnout:starts_with("election_type_") + prev_relative_turnout:starts_with("election_type_")) |>
  step_normalize(all_numeric_predictors())

### Elastic Net

# set up model
enet_mod <- linear_reg(penalty = tune(), mixture = tune()) |>
  set_mode(mode = "regression") |>
  set_engine(engine = "glmnet")

# set up grid
enet_grid <- grid_regular(
  penalty(range = c(-3, 3)),
  mixture(range = c(0, 1)),
  levels = 10
)

# First Training Set

# set up workflow for first training set
enet_wf_one <- workflow() |>
  add_recipe(recipe = on_off_model_rec) |>
  add_model(spec = enet_mod)

# run the model on the first training set
enet_res_one <- enet_wf_one |>
  tune_grid(
    resamples = folds_on_off,
    grid = enet_grid,
    metrics = metric_set(rmse,mae)
  )

# check metrics
show_best(enet_res_one, metric = "rmse")

best_tuning_one <- enet_res_one |> select_best(metric = "rmse")

best_enet_res_one_folds <- enet_res_one |> 
  collect_metrics(summarize = FALSE) |> 
  filter(
    penalty == best_tuning_one$penalty, 
    mixture == best_tuning_one$mixture
  )

best_enet_res_one <- enet_res_one |> 
  collect_metrics() |> 
  filter(
    penalty == best_tuning_one$penalty, 
    mixture == best_tuning_one$mixture
  )

# Second Training Set

# set up workflow for second training set
enet_wf_two <- workflow() |>
  add_recipe(recipe = elec_type_model_rec) |>
  add_model(spec = enet_mod)

# run the model on the second training set (1 fold)
enet_res_two <- enet_wf_two |>
  tune_grid(
    resamples = folds_elec_type,
    grid = enet_grid,
    metrics = metric_set(rmse,mae)
  )

# check metrics
show_best(enet_res_two, metric = "rmse")

best_tuning_two <- enet_res_two |> select_best(metric = "rmse")

best_enet_res_two <- enet_res_two |> 
  collect_metrics() |> 
  filter(
    penalty == best_tuning_two$penalty, 
    mixture == best_tuning_two$mixture
  )

### Random Forests

# used 2 as the minimums...I don't think it makes sense to go lower even if the best models choose those specs?
# set grid
rf_grid <- grid_regular(
  mtry(range = c(2, 17)),
  min_n(range = c(2, 80)),
  levels = 4
)

# set model
# choosing not to tune tree due to number of models it would have to run
# and after testing, it seems that differing amounts of trees do not matter much after > 200
rf_mod <- rand_forest(trees = 500, mtry = tune(), min_n = tune()) |>
  set_mode(mode = "regression") |>
  set_engine(engine = "ranger", importance = "impurity")

# First training set

# set workflow for first training set
rf_wf_one <- workflow() |>
  add_recipe(recipe = on_off_model_rec) |>
  add_model(spec = rf_mod)

# run model on first training set
rf_res_one <- rf_wf_one |>
  tune_grid(
    resamples = folds_on_off,
    grid = rf_grid,
    metrics = metric_set(rmse,mae)
  )

# check metrics
show_best(rf_res_one, metric = "rmse")

best_rf_tuning_one <- rf_res_one |> select_best(metric = "rmse")

best_rf_res_one_folds <- rf_res_one |> 
  collect_metrics(summarize = FALSE) |> 
  filter(
    mtry == best_rf_tuning_one$mtry, 
    min_n == best_rf_tuning_one$min_n
  )

best_rf_res_one <- rf_res_one |> 
  collect_metrics() |> 
  filter(
    mtry == best_rf_tuning_one$mtry, 
    min_n == best_rf_tuning_one$min_n
  )

# Second training set

# set workflow for second training set
rf_wf_two <- workflow() |>
  add_recipe(recipe = elec_type_model_rec) |>
  add_model(spec = rf_mod)

# run model on second training set
rf_res_two <- rf_wf_two |>
  tune_grid(
    resamples = folds_elec_type,
    grid = rf_grid,
    metrics = metric_set(rmse,mae)
  )

# check metrics
show_best(rf_res_two, metric = "rmse")

best_rf_tuning_two <- rf_res_two |> select_best(metric = "rmse")

best_rf_res_two <- rf_res_two |> 
  collect_metrics() |> 
  filter(
    mtry == best_rf_tuning_two$mtry, 
    min_n == best_rf_tuning_two$min_n
  )

# collect all the best
best_models <- bind_rows(
    best_enet_res_one |> mutate(model = "Elastic Net - on/off year"),
    best_enet_res_two |> mutate(model = "Elastic Net - election type"),
    best_rf_res_one |> mutate(model = "Random Forest - on/off year"),
    best_rf_res_two |> mutate(model = "Random Forest - election type")
  ) |>
  select(model, penalty, mixture, mtry, min_n, n, .metric, mean, std_err) |>
  pivot_wider(names_from = .metric, values_from = c(mean, std_err)) |>
  rename(rmse = mean_rmse, mae = mean_mae,rmse_se = std_err_rmse, mae_se = std_err_mae)

# finalize workflow for the best model and save it so other scripts can access

final_wf <- enet_wf_one |> finalize_workflow(select_best(enet_res_two, metric = "rmse"))
saveRDS(final_wf, "Data/elastic_net_final_wf.rds")
