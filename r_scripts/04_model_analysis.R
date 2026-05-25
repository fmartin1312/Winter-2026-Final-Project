# Model selection/comparison & analysis

# load packages ----
library(tidyverse)
library(tidymodels)

# handle common conflicts
tidymodels_prefer()

# list all .rda in a folder
load("results/fitted_models/null_fit_v2.rda")
load("results/fitted_models/lm_fit_v2.rda")
load("results/fitted_models/tuned_lasso_v2.rda")
load("results/fitted_models/tuned_ridge_v2.rda")
load("results/fitted_models/tuned_rf_v2.rda")
load("results/fitted_models/tuned_bt_v2.rda")

# groups workflows into a single obj
model_results <- as_workflow_set(
  OLS = lm_fit_v2, 
  null = null_fit_v2,
  lasso = tuned_lasso_v2, 
  ridge = tuned_ridge_v2, 
  rand_forest = tuned_rf_v2, 
  boost_tree = tuned_bt_v2
)

# use autoplot to visualize rmse for all model types
model_results %>% 
  autoplot(metric = "rmse", select_best = TRUE) + 
  aes(color = wflow_id)

# we can extract all evaluations of a wflow set object using collect_metrics() functions
perf_metrics <- model_results %>% 
  collect_metrics() %>% 
  filter(.metric == "rmse") %>% 
  group_by(wflow_id) %>% 
  slice_min(mean) %>% 
  arrange(mean) %>% 
  ungroup() %>% 
  mutate(
    model = wflow_id, 
    metric = .metric, 
  ) %>% 
  select(model, metric, mean, std_err, -wflow_id)
  

view(perf_metrics)

save(perf_metrics, file = "results/final_results/perf_metrics.rda")
