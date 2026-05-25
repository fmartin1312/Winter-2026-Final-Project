# Define and fit OLS model 

# load packages ----
library(tidyverse)
library(tidymodels)

# handle common conflicts
tidymodels_prefer()

# load training data
load("data/student_fold.rda")
load("data/student_train.rda")

# load pre-processing/feature engineering/recipe
load(file = "results/recipes/student_recipe_lm.rda")
load(file = "results/recipes/student_recipe_lm_v2.rda")
load(file = "results/recipes/student_recipe_lm_v3.rda")

# model specifications ----
lm_spec <- 
  linear_reg() %>%  
  set_engine("lm") %>%  
  set_mode("regression") 

# define workflows ----
lm_wflow <- workflow() %>% 
  add_recipe(student_recipe_lm) %>% 
  add_model(lm_spec)

lm_wflow_v2 <- workflow() %>% 
  add_recipe(student_recipe_lm_v2) %>% 
  add_model(lm_spec)

lm_wflow_v3 <- workflow() %>% 
  add_recipe(student_recipe_lm_v3) %>% 
  add_model(lm_spec)

# fit workflow on folded data set
lm_fit <- lm_wflow %>% 
  fit_resamples(
    resamples = student_fold, 
    metrics = metric_set(rmse, rsq, mae), 
    control = control_resamples(save_workflow = TRUE)
  )

lm_fit_v2 <- lm_wflow_v2 %>% 
  fit_resamples(
    resamples = student_fold, 
    metrics = metric_set(rmse, rsq, mae), 
    control = control_resamples(save_workflow = TRUE)
  )

lm_fit_v3 <- lm_wflow_v3 %>% 
  fit_resamples(
    resamples = student_fold, 
    metrics = metric_set(rmse, rsq, mae), 
    control = control_resamples(save_workflow = TRUE)
  )

bind_rows(
  collect_metrics(lm_fit) %>% mutate(model = "v1"),
  collect_metrics(lm_fit_v2) %>% mutate(model = "v2"),
  collect_metrics(lm_fit_v3) %>% mutate(model = "v3")
)

# write out results (fitted/trained workflows) ----
save(lm_spec, file = "results/specified_models/lm_spec.rda")
save(lm_wflow, file = "results/workflows/lm_wflow.rda")
save(lm_fit, file = "results/fitted_models/lm_fit.rda")
save(lm_wflow_v2, file = "results/workflows/lm_wflow_v2.rda")
save(lm_fit_v2, file = "results/fitted_models/lm_fit_v2.rda")