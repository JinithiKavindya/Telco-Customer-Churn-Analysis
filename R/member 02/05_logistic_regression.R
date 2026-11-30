# Member 02 - Logistic Regression

source("R/member 02/01_setup.R")

train_data <- readRDS(
  file.path(results_path, "training_data.rds")
)

test_data <- readRDS(
  file.path(results_path, "testing_data.rds")
)

train_data$Churn <- factor(
  train_data$Churn,
  levels = c("No", "Yes")
)

test_data$Churn <- factor(
  test_data$Churn,
  levels = c("No", "Yes")
)

cat("\n===== LOGISTIC REGRESSION DATA =====\n")

cat("\nTraining Dataset:\n")
print(dim(train_data))

cat("\nTesting Dataset:\n")
print(dim(test_data))

cat("\nTarget Variable Levels:\n")
print(levels(train_data$Churn))

# Train Logistic Regression Model

logistic_model <- glm(
  Churn ~ .,
  data = train_data,
  family = binomial(link = "logit")
)

cat("\n===== LOGISTIC REGRESSION SUMMARY =====\n")

print(summary(logistic_model))

cat("\n===== MODEL VALIDATION =====\n")

cat("Model Converged:", logistic_model$converged, "\n")

cat("AIC:", AIC(logistic_model), "\n")

cat(
  "Aliased Coefficients:",
  sum(is.na(coef(logistic_model))),
  "\n"
)

# Fix Logistic Regression Singularities

initial_logistic_model <- logistic_model

logistic_train <- train_data
logistic_test <- test_data

service_columns <- c(
  "MultipleLines",
  "OnlineSecurity",
  "OnlineBackup",
  "DeviceProtection",
  "TechSupport",
  "StreamingTV",
  "StreamingMovies"
)

stopifnot(
  all(service_columns %in% names(logistic_train)),
  all(service_columns %in% names(logistic_test))
)

for (column in service_columns) {
  
  logistic_train[[column]] <- factor(
    ifelse(
      logistic_train[[column]] == "Yes",
      "Yes", "No"
    ),
    levels = c("No", "Yes")
  )
  
  logistic_test[[column]] <- factor(
    ifelse(
      logistic_test[[column]] == "Yes",
      "Yes", "No"
    ),
    levels = c("No", "Yes")
  )
}

logistic_model <- glm(
  Churn ~ .,
  data = logistic_train,
  family = binomial(link = "logit")
)

cat("\n===== CORRECTED LOGISTIC REGRESSION =====\n")

print(summary(logistic_model))

cat("\n===== CORRECTED MODEL VALIDATION =====\n")

cat(
  "Model Converged:",
  logistic_model$converged, "\n"
)

cat(
  "Aliased Coefficients:",
  sum(is.na(coef(logistic_model))), "\n"
)

cat(
  "Null Deviance:",
  logistic_model$null.deviance, "\n"
)

cat(
  "Residual Deviance:",
  logistic_model$deviance, "\n"
)

cat(
  "AIC:",
  AIC(logistic_model), "\n"
)

cat(
  "Training Observations:",
  nobs(logistic_model), "\n"
)

# Logistic Regression Customer Churn Prediction

stopifnot(logistic_model$converged)
stopifnot(!anyNA(coef(logistic_model)))
stopifnot(nrow(logistic_test) == nrow(test_data))

logistic_probability <- predict(
  logistic_model,
  newdata = logistic_test,
  type = "response"
)

stopifnot(all(is.finite(logistic_probability)))

logistic_prediction <- factor(
  ifelse(logistic_probability >= 0.5, "Yes", "No"),
  levels = c("No", "Yes")
)

logistic_results <- data.frame(
  Actual_Churn = logistic_test$Churn,
  Predicted_Probability = logistic_probability,
  Predicted_Churn = logistic_prediction
)

cat("\n===== LOGISTIC REGRESSION PREDICTIONS =====\n")

print(head(logistic_results, 10))

cat("\n===== PREDICTION DISTRIBUTION =====\n")

print(table(logistic_prediction))

cat("\n===== TOTAL PREDICTIONS =====\n")

print(nrow(logistic_results))

cat("\nCustomer churn prediction completed successfully!\n")

write.csv(
  logistic_results,
  file.path(
    results_path,
    "06_logistic_regression_predictions.csv"
  ),
  row.names = FALSE
)

# Logistic Regression Confusion Matrix

logistic_cm <- caret::confusionMatrix(
  data = logistic_prediction,
  reference = logistic_test$Churn,
  positive = "Yes"
)

cat("\n===== LOGISTIC REGRESSION CONFUSION MATRIX =====\n")

print(logistic_cm)

# Logistic Regression Evaluation Metrics

logistic_metrics <- data.frame(
  Model = "Logistic Regression",
  Accuracy = unname(
    logistic_cm$overall["Accuracy"]
  ),
  Precision = unname(
    logistic_cm$byClass["Precision"]
  ),
  Recall = unname(
    logistic_cm$byClass["Recall"]
  ),
  F1_Score = unname(
    logistic_cm$byClass["F1"]
  ),
  Specificity = unname(
    logistic_cm$byClass["Specificity"]
  )
)

cat("\n===== LOGISTIC REGRESSION EVALUATION METRICS =====\n")

print(logistic_metrics)

cat("\n===== EVALUATION METRICS AS PERCENTAGES =====\n")

print(round(logistic_metrics[, -1] * 100, 2))

# Logistic Regression Confusion Matrix

logistic_cm <- caret::confusionMatrix(
  data = factor(
    logistic_prediction,
    levels = c("No", "Yes")
  ),
  reference = factor(
    logistic_test$Churn,
    levels = c("No", "Yes")
  ),
  positive = "Yes"
)

cat("\n===== LOGISTIC REGRESSION CONFUSION MATRIX =====\n")

print(logistic_cm)

# Export Logistic Regression Confusion Matrix

write.csv(
  as.data.frame(logistic_cm$table),
  file.path(
    results_path,
    "07_logistic_confusion_matrix.csv"
  ),
  row.names = FALSE
)

cat("\nConfusion Matrix exported successfully!\n")
# Export Logistic Regression Evaluation Metrics

logistic_metrics <- data.frame(
  Model = "Logistic Regression",
  Accuracy = unname(logistic_cm$overall["Accuracy"]),
  Precision = unname(logistic_cm$byClass["Precision"]),
  Recall = unname(logistic_cm$byClass["Recall"]),
  F1_Score = unname(logistic_cm$byClass["F1"]),
  Sensitivity = unname(logistic_cm$byClass["Sensitivity"]),
  Specificity = unname(logistic_cm$byClass["Specificity"])
)

print(logistic_metrics)

write.csv(
  logistic_metrics,
  file.path(
    results_path,
    "08_logistic_evaluation_metrics.csv"
  ),
  row.names = FALSE
)

cat("\nEvaluation metrics exported successfully!\n")

# ROC Curve and AUC Analysis

library(pROC)

logistic_roc <- roc(
  response = logistic_results$Actual_Churn,
  predictor = logistic_results$Predicted_Probability,
  levels = c("No", "Yes"),
  direction = "<"
)

logistic_auc <- as.numeric(auc(logistic_roc))

cat("\n===== LOGISTIC REGRESSION ROC AND AUC =====\n")

cat("AUC Value:", round(logistic_auc, 4), "\n")

cat(
  "AUC Percentage:",
  round(logistic_auc * 100, 2),
  "%\n"
)

print(logistic_roc)

# Graph 05 - Logistic Regression ROC Curve

graph05 <- ggroc(
  logistic_roc,
  legacy.axes = TRUE,
  colour = "#2563EB",
  linewidth = 1.3
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  labs(
    title = "Logistic Regression ROC Curve",
    subtitle = paste(
      "Area Under the Curve (AUC):",
      round(logistic_auc, 4)
    ),
    x = "False Positive Rate",
    y = "True Positive Rate"
  ) +
  coord_equal() +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

print(graph05)
ggsave(
  filename = file.path(
    graphs_path,
    "05_logistic_roc_curve.png"
  ),
  plot = graph05,
  width = 8,
  height = 7,
  dpi = 300
)

cat("\nROC Curve saved successfully!\n")

# Export AUC Results

auc_results <- data.frame(
  Model = "Logistic Regression",
  AUC = logistic_auc,
  AUC_Percentage = logistic_auc * 100
)

print(auc_results)

write.csv(
  auc_results,
  file.path(
    results_path,
    "09_logistic_auc_results.csv"
  ),
  row.names = FALSE
)

cat("\nAUC results exported successfully!\n")
