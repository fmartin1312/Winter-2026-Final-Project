# Define and fit lasso model 

# load packages ----
library(tidyverse)
library(tidymodels)

# handle common conflicts
tidymodels_prefer()

# load data
load("data/student_train.rda")
load("data/student_fold.rda")

# load pre-processing/feature engineering/recipe
load(file = "results/recipes/student_recipe_lm.rda")
load(file = "results/recipes/student_recipe_lm_v2.rda")
load(file = "results/recipes/student_recipe_lm_v3.rda")

# model specifications ----
lasso_mod <- linear_reg(
  penalty = tune(), 
  mixture = 1
) %>% 
  set_engine("glmnet")

# define workflows ----
lasso_wflow_v1 <- workflow() %>%  
  add_model(lasso_mod) %>%  
  add_recipe(student_recipe_lm)

lasso_wflow_v2 <- workflow() %>%  
  add_model(lasso_mod) %>%  
  add_recipe(student_recipe_lm_v2)

lasso_wflow_v3 <- workflow() %>%  
  add_model(lasso_mod) %>%  
  add_recipe(student_recipe_lm_v3)


# hyper-parameter tuning values ----
lasso_params <- extract_parameter_set_dials(lasso_mod)
lasso_params

# change hyperparameter ranges
lasso_params <- extract_parameter_set_dials(lasso_mod) |> 
  update(
    penalty = penalty(c(-4, 1))
  ) 

# create grid on parameters
lasso_grid <- grid_regular(lasso_params, levels = 5)

tuned_lasso_v1 <- tune_grid(
  lasso_wflow_v1, 
  resamples = student_fold,
  grid = lasso_grid, 
  metrics = metric_set(rmse, rsq),
  control = control_grid(save_workflow = TRUE)
)

tuned_lasso_v2 <- tune_grid(
  lasso_wflow_v2, 
  resamples = student_fold,
  grid = lasso_grid, 
  metrics = metric_set(rmse, rsq),
  control = control_grid(save_workflow = TRUE)
)

tuned_lasso_v3 <- tune_grid(
  lasso_wflow_v3, 
  resamples = student_fold,
  grid = lasso_grid, 
  metrics = metric_set(rmse, rsq),
  control = control_grid(save_workflow = TRUE)
)

lasso_results <- bind_rows(
  show_best(tuned_lasso_v1, metric = "rmse") %>% mutate(recipe = "v1"),
  show_best(tuned_lasso_v2, metric = "rmse") %>% mutate(recipe = "v2"), 
  show_best(tuned_lasso_v3, metric = "rmse") %>% mutate(recipe = "v3")
)
lasso_results

# save fitted model(s)
save(lasso_mod, file = "results/specified_models/lasso_mod.rda")
save(lasso_wflow_v2, file = "results/workflows/lasso_wflow_v2.rda")
save(tuned_lasso_v2, file = "results/fitted_models/tuned_lasso_v2.rda")
