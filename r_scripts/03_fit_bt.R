# Define and fit boosted trees model 

# load packages ----
library(tidyverse)
library(tidymodels)
library(xgboost)

set.seed(12345)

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
bt_mod <- 
  boost_tree( 
    min_n = tune(),
    mtry = tune(),
    learn_rate = tune(),
    trees = tune()
  ) %>% 
  set_engine("xgboost") %>%  
  set_mode("regression")

# workflow 
bt_wflow_v2 <- workflow() %>% 
  add_model(bt_mod) %>% 
  add_recipe(student_recipe_tree_v2)

# change hyperparameter ranges
bt_params <- extract_parameter_set_dials(bt_mod) %>%
  update(
    mtry = mtry(c(1, 30)),
    min_n = min_n(c(2, 20)),
    trees = trees(c(500, 1000)), 
    learn_rate = learn_rate(c(-3, -0.5))
  )

# build tuning grid
bt_grid <- grid_latin_hypercube(bt_params, size = 30)

# fit workflow on folded data set
t0 <- Sys.time()
tuned_bt_v2 <- bt_wflow_v2 %>% 
  tune_grid(
    resamples = student_fold, 
    grid = bt_grid, 
    metrics = metric_set(rmse, rsq, mae),
    control = control_grid(save_workflow = TRUE, verbose = TRUE)
  )
tuned_bt_v2

t1 <- Sys.time()
t1 - t0

bt_results <- bind_rows(
  show_best(tuned_bt_v2, metric = "rmse") %>% mutate(recipe = "v2"), 
)
bt_results

# save fitted model(s)
save(bt_mod, file = "results/specified_models/bt_mod.rda")
save(bt_wflow_v2, file = "results/workflows/bt_wflow_v2.rda")
save(tuned_bt_v2, file = "results/fitted_models/tuned_bt_v2.rda")