source("R/member 02/01_setup.R")

telco <- read.csv(
  dataset_path,
  check.names = FALSE
)

cat("\n===== MODEL DATA INSPECTION =====\n")

print(dim(telco))

cat("\n===== COLUMN NAMES =====\n")

print(names(telco))

cat("\n===== DATA TYPES =====\n")

str(telco)

cat("\n===== TARGET VARIABLE =====\n")

print(table(telco$Churn))

cat("\n===== CHURN PERCENTAGES =====\n")

print(round(
  prop.table(table(telco$Churn)) * 100,
  2
))

cat("\n===== MISSING VALUES =====\n")

print(colSums(is.na(telco)))

cat("\n===== DUPLICATE CUSTOMER IDs =====\n")

stopifnot("customerID" %in% names(telco))

print(sum(duplicated(telco$customerID)))

# Predictor Selection

excluded_variables <- c(
  "customerID",
  "num_addon_services",
  "tenure_group",
  "monthly_charge_band"
)

model_data <- telco[
  , !names(telco) %in% excluded_variables,
  drop = FALSE
]

# Convert target variable

model_data$Churn <- factor(
  model_data$Churn,
  levels = c("No", "Yes")
)

# Convert SeniorCitizen to categorical

model_data$SeniorCitizen <- factor(
  model_data$SeniorCitizen,
  levels = c(0, 1),
  labels = c("No", "Yes")
)

# Convert character variables to factors

character_columns <- sapply(
  model_data,
  is.character
)

model_data[character_columns] <- lapply(
  model_data[character_columns],
  factor
)

# Validate model dataset

stopifnot(
  ncol(model_data) == 20,
  !anyNA(model_data)
)

cat("\n===== EXCLUDED VARIABLES =====\n")

print(excluded_variables)

cat("\n===== MODEL DATA DIMENSIONS =====\n")

print(dim(model_data))

cat("\n===== SELECTED PREDICTORS =====\n")

print(setdiff(names(model_data), "Churn"))

cat("\n===== NUMBER OF PREDICTORS =====\n")

print(ncol(model_data) - 1)

cat("\n===== TARGET VARIABLE =====\n")

print(table(model_data$Churn))

cat("\nModel preparation completed successfully!\n")

# Training and Testing Dataset Split

library(caret)

set.seed(123)

train_index <- as.vector(createDataPartition(
  model_data$Churn,
  p = 0.80,
  list = FALSE
))

train_data <- model_data[
  train_index, ,
  drop = FALSE
]

test_data <- model_data[
  -train_index, ,
  drop = FALSE
]

stopifnot(
  nrow(train_data) + nrow(test_data) ==
    nrow(model_data)
)

stopifnot(
  length(intersect(
    rownames(train_data),
    rownames(test_data)
  )) == 0
)

cat("\n===== TRAINING DATASET =====\n")

print(dim(train_data))
print(table(train_data$Churn))

cat("\n===== TESTING DATASET =====\n")

print(dim(test_data))
print(table(test_data$Churn))

cat("\n===== TRAINING CLASS PERCENTAGES =====\n")

print(round(
  prop.table(table(train_data$Churn)) * 100,
  2
))

cat("\n===== TESTING CLASS PERCENTAGES =====\n")

print(round(
  prop.table(table(test_data$Churn)) * 100,
  2
))

cat("\nDataset splitting completed successfully!\n")

# Export Dataset Split Summary

split_summary <- data.frame(
  Dataset = c("Training", "Testing"),
  Customers = c(
    nrow(train_data),
    nrow(test_data)
  ),
  Churn_No = c(
    sum(train_data$Churn == "No"),
    sum(test_data$Churn == "No")
  ),
  Churn_Yes = c(
    sum(train_data$Churn == "Yes"),
    sum(test_data$Churn == "Yes")
  )
)

split_summary$Percentage <- round(
  split_summary$Customers /
    nrow(model_data) * 100,
  2
)

split_summary$Churn_Rate <- round(
  split_summary$Churn_Yes /
    split_summary$Customers * 100,
  2
)

cat("\n===== DATASET SPLIT SUMMARY =====\n")

print(split_summary)

write.csv(
  split_summary,
  file.path(
    results_path,
    "05_dataset_split_summary.csv"
  ),
  row.names = FALSE
)

cat("\nDataset split summary exported successfully!\n")

# Save Training and Testing Datasets

saveRDS(
  train_data,
  file.path(
    results_path,
    "training_data.rds"
  )
)

saveRDS(
  test_data,
  file.path(
    results_path,
    "testing_data.rds"
  )
)

cat("\nTraining and testing datasets saved successfully!\n")

cat("\n===== SAVED RESULT FILES =====\n")

print(list.files(results_path))

