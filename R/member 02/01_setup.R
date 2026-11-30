library(tidyverse)
library(caret)
library(rpart)
library(rpart.plot)
library(pROC)
library(broom)
library(scales)

set.seed(123)

dataset_path <- "data/cleaned telco churn.csv"

graphs_path <- "outputs/Output member 2/Graphs"

results_path <- "outputs/Output member 2/Results"

screenshots_path <- "outputs/Output member 2/Screenshots"

dir.create(graphs_path,
           recursive = TRUE,
           showWarnings = FALSE)

dir.create(results_path,
           recursive = TRUE,
           showWarnings = FALSE)

dir.create(screenshots_path,
           recursive = TRUE,
           showWarnings = FALSE)

stopifnot(file.exists(dataset_path))

print("Member 02 setup completed successfully")
