# Setup pre-processing/recipes/feature engineering

# load packages ----
library(tidyverse)
library(tidymodels)

# handle common conflicts
tidymodels_prefer()

# load training data ----
load("data/student_train.rda")

# build lm recipe ----
student_recipe_lm <- recipe(score_log10 ~ ., data = student_train) %>%
  step_impute_mode(all_nominal_predictors()) %>% 
  step_dummy(all_nominal_predictors()) %>%
  step_zv(all_predictors()) %>%  
  step_normalize(all_numeric_predictors()) 
  

# check recipe
student_recipe_lm %>%  
  prep() %>%  
  bake(new_data = NULL) %>%  
  glimpse()

# build tree-based recipe ----
student_recipe_tree <- recipe(score_log10 ~ ., data = student_train) %>%
  step_impute_mode(all_nominal_predictors()) %>% 
  step_dummy(all_nominal_predictors()) %>%
  step_zv(all_predictors())

# check recipe
student_recipe_tree %>%  
  prep() %>%  
  bake(new_data = NULL) %>%  
  glimpse()


# interaction recipe
student_recipe_lm_v2 <- recipe(score_log10 ~ ., data = student_train) %>%
  step_impute_median(all_numeric_predictors()) %>% 
  step_impute_mode(all_nominal_predictors()) %>% 
  step_dummy(all_nominal_predictors()) %>%
  step_interact(terms = ~ Hours_Studied:Attendance +
                  Hours_Studied:Previous_Scores +
                  Attendance:Previous_Scores) %>%
  step_zv(all_predictors()) %>%  
  step_normalize(all_numeric_predictors())

# check recipe
student_recipe_tree %>%  
  prep() %>%  
  bake(new_data = NULL) %>%  
  glimpse()


# combination recipe
student_recipe_lm_v3 <- recipe(score_log10 ~ ., data = student_train) %>%
  step_impute_median(all_numeric_predictors()) %>% 
  step_impute_mode(all_nominal_predictors()) %>% 
  step_YeoJohnson(all_numeric_predictors()) %>% 
  step_dummy(all_nominal_predictors()) %>%
  step_interact(terms = ~ Hours_Studied:Attendance +
                  Previous_Scores:Attendance) %>%
  step_corr(all_numeric_predictors(), threshold = 0.9) %>%
  step_zv(all_predictors()) %>%  
  step_normalize(all_numeric_predictors())

# check recipe
student_recipe_tree %>%  
  prep() %>%  
  bake(new_data = NULL) %>%  
  glimpse()


# interaction recipe tree
student_recipe_tree_v2 <- recipe(score_log10 ~ ., data = student_train) %>%
  step_impute_median(all_numeric_predictors()) %>% 
  step_impute_mode(all_nominal_predictors()) %>% 
  step_dummy(all_nominal_predictors()) %>%
  step_interact(terms = ~ Hours_Studied:Attendance +
                  Hours_Studied:Previous_Scores +
                  Attendance:Previous_Scores) %>%
  step_zv(all_predictors())

# check recipe
student_recipe_tree_v2 %>%  
  prep() %>%  
  bake(new_data = NULL) %>%  
  glimpse()

# write out recipe(s) ----
save(student_recipe_lm, file = "results/recipes/student_recipe_lm.rda")
save(student_recipe_tree, file = "results/recipes/student_recipe_tree.rda")
save(student_recipe_lm_v2, file = "results/recipes/student_recipe_lm_v2.rda")
save(student_recipe_lm_v3, file = "results/recipes/student_recipe_lm_v3.rda")
save(student_recipe_tree_v2, file = "results/recipes/student_recipe_tree_v2.rda")




