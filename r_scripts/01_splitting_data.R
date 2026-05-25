# Initial data splitting, & data folding

# load packages ----
library(tidyverse)
library(tidymodels)


# handle common conflicts
tidymodels_prefer()

# Task 1 - load data
student_performance <- read_csv("data/StudentPerformanceFactors.csv") %>% 
  mutate(
    score_log10 = log10(Exam_Score),
    Parental_Involvement = as.factor(Parental_Involvement), 
    Access_to_Resources = as.factor(Access_to_Resources), 
    Extracurricular_Activities = as.factor(Extracurricular_Activities), 
    Motivation_Level = as.factor(Motivation_Level), 
    Internet_Access = as.factor(Internet_Access), 
    Family_Income = as.factor(Family_Income), 
    Teacher_Quality = as.factor(Teacher_Quality), 
    School_Type = as.factor(School_Type), 
    Peer_Influence = as.factor(Peer_Influence), 
    Learning_Disabilities = as.factor(Learning_Disabilities), 
    Parental_Education_Level = as.factor(Parental_Education_Level), 
    Distance_from_Home = as.factor(Distance_from_Home), 
    Gender = as.factor(Gender) 
    ) %>% 
  select(-Exam_Score)

# training/testing split
set.seed(301)

student_split <- initial_split(student_performance, prop = 0.8, strata = score_log10)

student_train <- training(student_split)
student_test <- testing(student_split)

save(student_train, file = "data/student_train.rda")
save(student_test, file = "data/student_test.rda")

# Folded data
set.seed(456)
student_fold <- vfold_cv(student_train, v = 10, repeats = 5, strata = score_log10)

save(student_fold, file = "data/student_fold.rda")
