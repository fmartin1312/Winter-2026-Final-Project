# Define and fit random forest models 

# load packages ----
library(tidyverse)
library(tidymodels)
library(ranger)
library(future)

set.seed(1234)

# handle common conflicts
tidymodels_prefer()

# load data for recipe
load("data/student_train.rda")
load("data/student_fold.rda")

# load recipe
load(file = "results/recipes/student_recipe_tree_v2.rda")

# enable parallel computing
num_cores <- parallel::detectCores(logical = FALSE) 
plan(multisession, workers = num_cores) 

# model spec 
rf_mod <- 
  rand_forest(trees = tune(), min_n = tune(), mtry = tune()) %>%
  set_engine("ranger") %>% 
  set_mode("regression")

# workflow 
rf_wflow_v2 <- workflow() %>% 
  add_model(rf_mod) %>% 
  add_recipe(student_recipe_tree_v2)

# change hyperparameter ranges
rf_params <- extract_parameter_set_dials(rf_mod) %>%
  update(
    mtry = mtry(c(1, 30)),
    min_n = min_n(c(2, 20)),
    trees = trees(c(200, 1000))
  )

# build tuning grid
rf_grid <- grid_regular(rf_params, 
                        levels = c(5, 4, 3))

# fit workflow on folded data set
t0 <- Sys.time()
tuned_rf_v2 <- rf_wflow_v2 %>% 
  tune_grid(
    resamples = student_fold, 
    grid = rf_grid, 
    metrics = metric_set(rmse, rsq, mae),
    control = control_grid(save_workflow = TRUE, verbose = TRUE)
  )
tuned_rf_v2

t1 <- Sys.time()
t1 - t0

rf_results <- bind_rows(
  show_best(tuned_rf_v2, metric = "rmse") %>% mutate(recipe = "v2"), 
)
rf_results

# save fitted model(s)
save(rf_mod, file = "results/specified_models/rf_mod.rda")
save(rf_wflow_v2, file = "results/workflows/rf_wflow_v2.rda")
save(tuned_rf_v2, file = "results/fitted_models/tuned_rf_v2.rda")
