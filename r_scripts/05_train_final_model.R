# Train final model

# load packages ----
library(tidyverse)
library(tidymodels)
library(doMC)

# handle common conflicts
tidymodels_prefer()

# load training data and tuned workflow
load("results/workflows/lm_wflow_v2.rda")
load("results/fitted_models/tuned_lasso_v2.rda")

# finalize workflow
final_wflow <- tuned_lasso_v2 |> 
  extract_workflow(tuned_lasso_v2) |>  
  finalize_workflow(select_best(tuned_lasso_v2, metric = "rmse"))

final_wflow_ridge <- tuned_ridge_v2 |> 
  extract_workflow(tuned_ridge_v2) |>  
  finalize_workflow(select_best(tuned_ridge_v2, metric = "rmse"))

# train final model ----
# set seed
set.seed(12345)

final_fit_lasso <- fit(final_wflow, student_train)

final_fit_ridge <- fit(final_wflow_ridge, student_train)

final_fit_lm <- fit(lm_wflow_v2, student_train)





