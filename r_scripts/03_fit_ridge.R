# Define and fit ridge model 

# load packages ----
library(tidyverse)
library(tidymodels)

# handle common conflicts
tidymodels_prefer()

# load  data for recipe
load("data/student_train.rda")
load("data/student_fold.rda")

# load pre-processing/feature engineering/recipe
load(file = "results/recipes/student_recipe_lm.rda")
load(file = "results/recipes/student_recipe_lm_v2.rda")
load(file = "results/recipes/student_recipe_lm_v3.rda")

# model specifications ----
ridge_mod <- linear_reg(
  penalty = tune(), 
  mixture = 0
) %>% 
  set_engine("glmnet")

# define workflows ----
ridge_wflow_v1 <- workflow() %>%  
  add_model(ridge_mod) %>%  
  add_recipe(student_recipe_lm)

ridge_wflow_v2 <- workflow() %>%  
  add_model(ridge_mod) %>%  
  add_recipe(student_recipe_lm_v2)

ridge_wflow_v3 <- workflow() %>%  
  add_model(ridge_mod) %>%  
  add_recipe(student_recipe_lm_v3)


# hyper-parameter tuning values ----
ridge_params <- extract_parameter_set_dials(ridge_mod)
ridge_params

# change hyperparameter ranges
ridge_params <- extract_parameter_set_dials(ridge_mod) |> 
  update(
    penalty = penalty(c(-4, 1))
  ) 

# create grid on parameters
ridge_grid <- grid_regular(ridge_params, levels = 5)

tuned_ridge_v1 <- tune_grid(
  ridge_wflow_v1, 
  resamples = student_fold,
  grid = ridge_grid, 
  metrics = metric_set(rmse, rsq),
  control = control_grid(save_workflow = TRUE)
)

tuned_ridge_v2 <- tune_grid(
  ridge_wflow_v2, 
  resamples = student_fold,
  grid = ridge_grid, 
  metrics = metric_set(rmse, rsq),
  control = control_grid(save_workflow = TRUE)
)

tuned_ridge_v3 <- tune_grid(
  ridge_wflow_v3, 
  resamples = student_fold,
  grid = ridge_grid, 
  metrics = metric_set(rmse, rsq),
  control = control_grid(save_workflow = TRUE)
)

ridge_results <- bind_rows(
  show_best(tuned_ridge_v1, metric = "rmse") %>% mutate(recipe = "v1"),
  show_best(tuned_ridge_v2, metric = "rmse") %>% mutate(recipe = "v2"), 
  show_best(tuned_ridge_v3, metric = "rmse") %>% mutate(recipe = "v3")
)
ridge_results

# save fitted model(s)
save(ridge_mod, file = "results/specified_models/ridge_mod.rda")
save(ridge_wflow_v2, file = "results/workflows/ridge_wflow_v2.rda")
save(tuned_ridge_v2, file = "results/fitted_models/tuned_ridge_v2.rda")
