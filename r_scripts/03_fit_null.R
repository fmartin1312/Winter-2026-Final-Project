# Define and fit null models (null and very simple linear model)

# load packages ----
library(tidyverse)
library(tidymodels)
library(parsnip)

# handle common conflicts
tidymodels_prefer()

# load trained data for recipe
load("data/student_train.rda")

# load folded data for fitting
load("data/student_fold.rda")

# load recipe
load("results/recipes/student_recipe_null.rda")
load(file = "results/recipes/student_recipe_null_v2.rda")
load(file = "results/recipes/student_recipe_null_v3.rda")

# Null model ----

# model spec 
null_spec <- null_model() %>% 
  set_engine("parsnip") %>% 
  set_mode("regression")

# workflow 
null_wflow <- workflow() %>% 
  add_model(null_spec) %>% 
  add_recipe(student_recipe_null)

null_wflow_v2 <- workflow() %>% 
  add_recipe(student_recipe_null_v2) %>% 
  add_model(null_spec)

null_wflow_v3 <- workflow() %>% 
  add_recipe(student_recipe_null_v3) %>% 
  add_model(null_spec)

# fit workflow on folded data set
null_fit <- null_wflow %>% 
  fit_resamples(
    resamples = student_fold, 
    metrics = metric_set(rmse, rsq, mae), 
    control = control_resamples(save_workflow = TRUE)
  )

null_fit_v2 <- null_wflow_v2 %>% 
  fit_resamples(
    resamples = student_fold, 
    metrics = metric_set(rmse, rsq, mae), 
    control = control_resamples(save_workflow = TRUE)
  )

null_fit_v3 <- null_wflow_v3 %>% 
  fit_resamples(
    resamples = student_fold, 
    metrics = metric_set(rmse, rsq, mae), 
    control = control_resamples(save_workflow = TRUE)
  )

bind_rows(
  collect_metrics(null_fit) %>% mutate(model = "v1"),
  collect_metrics(null_fit_v2) %>% mutate(model = "v2"),
  collect_metrics(null_fit_v3) %>% mutate(model = "v3")
)

# save workflow and fitted model(s)
save(null_spec, file = "results/specified_models/null_spec.rda")
save(null_wflow, file = "results/workflows/null_wflow.rda")
save(null_fit, file = "results/fitted_models/null_fit.rda")
save(null_wflow_v2, file = "results/workflows/null_wflow_v2.rda")
save(null_fit_v2, file = "results/fitted_models/null_fit_v2.rda")