# Assess final model

# load packages ----
library(tidyverse)
library(tidymodels)
library(doMC)

# handle common conflicts
tidymodels_prefer()

# using testing data
load("data/student_test.rda")

results_tibble <- augment(final_fit_lm, new_data = student_test)

print(results_tibble)

save(results_tibble, file = "results/final_results/results_table.rda")


my_metrics <- metric_set(rmse, mae, rsq)

# Calculate them all at once
final_performance <- results_tibble %>% 
  my_metrics(truth = score_log10, estimate = .pred) %>% 
  rename(
    metric = .metric, 
    estimate = .estimate
  ) %>% 
  select(metric, estimate)

print(final_performance)

save(final_performance, file = "results/final_results/final_perf.rda")


# Real score calculations
real_score_pred <- predict(final_fit_lm, new_data = student_test) %>%
  bind_cols(student_test %>% select(score_log10)) %>%
  mutate(
    price_pred = 10^.pred,
    price_true = 10^score_log10
  )

print(real_score_pred)

save(real_score_pred, file = "results/final_results/real_score_pred.rda")


# Plot creation
result_plot <- ggplot(real_score_pred, aes(x = 10^(score_log10), y = 10^(.pred))) + 
  geom_point(alpha = 0.25) + 
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red") +
  coord_fixed() +
  labs(
    title = "OLS Model: Predicted vs. Actual Exam Score", 
    x = "Actual score", 
    y = "Predicted score") + 
  theme_minimal()

save(result_plot, file = "results/final_results/result_plot.rda")
