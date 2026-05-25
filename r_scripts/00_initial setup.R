# load packages
library(tidyverse)
library(naniar)

# load data set
student_performance <- read_csv("data/StudentPerformanceFactors.csv")

# examining data quality and complexity

student_performance %>% 
  filter(is.na())

glimpse(student_performance)

skimr::skim(student_performance)

var_types <- sapply(student_performance, class)

# plot variable types
type_counts <- as.data.frame(table(var_types))
colnames(type_counts) <- c("Variable_Type", "Count")

ggplot(type_counts, aes(x = Variable_Type, y = Count, fill = Variable_Type)) +
  geom_bar(stat = "identity") +
  labs(title = "Count of Variable Types in Lifestyle Dataset",
       x = "Variable Type",
       y = "Count", 
       color = "Variable Type")

# looking at distributions
ggplot(student_performance, aes(Gender)) + 
  geom_bar()

ggplot(student_performance, aes(Peer_Influence)) + 
  geom_bar()

gg_miss_var(student_performance) + 
  labs(title = "Variables from Dataset with Missing Values", 
       y = "# of Missing Values", 
       x = "Variable")

ggplot(student_performance, aes(Exam_Score)) + 
  geom_density() + 
  labs(title = "Distribution of Students' Exam Scores", 
       x = "Exam Score", 
       y = "Density")
