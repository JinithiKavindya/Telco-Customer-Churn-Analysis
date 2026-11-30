# Decision Tree Classification Model

library(rpart)
library(rpart.plot)
library(caret)
library(ggplot2)
library(pROC)

tree_train <- readRDS(
  file.path(results_path, "training_data.rds")
)

tree_test <- readRDS(
  file.path(results_path, "testing_data.rds")
)

cat("\n===== DECISION TREE DATASET =====\n")

cat("Training Dataset:", nrow(tree_train), "\n")

cat("Testing Dataset:", nrow(tree_test), "\n")

cat("\nTraining Churn Distribution:\n")
print(table(tree_train$Churn))

cat("\nTesting Churn Distribution:\n")
print(table(tree_test$Churn))

# Train Decision Tree Classification Model

set.seed(123)

tree_train$Churn <- factor(
  tree_train$Churn,
  levels = c("No", "Yes")
)

tree_test$Churn <- factor(
  tree_test$Churn,
  levels = c("No", "Yes")
)

tree_model <- rpart(
  Churn ~ .,
  data = tree_train,
  method = "class",
  control = rpart.control(
    cp = 0.01,
    minsplit = 20,
    minbucket = 7,
    maxdepth = 10,
    xval = 10
  )
)

cat("\n===== DECISION TREE MODEL =====\n")

print(tree_model)

# Decision Tree Model Validation

cat("\n===== DECISION TREE MODEL VALIDATION =====\n")

cat(
  "Model Created:",
  inherits(tree_model, "rpart"),
  "\n"
)

cat(
  "Training Observations:",
  tree_model$frame$n[1],
  "\n"
)

cat(
  "Number of Nodes:",
  nrow(tree_model$frame),
  "\n"
)

cat(
  "Number of Leaf Nodes:",
  sum(tree_model$frame$var == "<leaf>"),
  "\n"
)

cat(
  "Number of Splits:",
  sum(tree_model$frame$var != "<leaf>"),
  "\n"
)

cat("\nComplexity Parameter Table:\n")

printcp(tree_model)


# Decision Tree Optimization

cp_table <- tree_model$cptable

best_cp_index <- which.min(cp_table[, "xerror"])

best_cp <- cp_table[best_cp_index, "CP"]

best_cv_error <- cp_table[best_cp_index, "xerror"]

cat("\n===== DECISION TREE OPTIMIZATION =====\n")

cat("Best Complexity Parameter:", best_cp, "\n")

cat("Minimum Cross-validation Error:", best_cv_error, "\n")

print(cp_table)

# Decision Tree Pruning

pruned_tree <- prune(
  tree_model,
  cp = best_cp
)

cat("\n===== PRUNED DECISION TREE =====\n")

print(pruned_tree)

cat("\nOriginal Tree Nodes:",
    nrow(tree_model$frame), "\n")

cat("Pruned Tree Nodes:",
    nrow(pruned_tree$frame), "\n")

cat("Original Tree Splits:",
    sum(tree_model$frame$var != "<leaf>"), "\n")

cat("Pruned Tree Splits:",
    sum(pruned_tree$frame$var != "<leaf>"), "\n")

# Export Decision Tree Optimization Results

tree_optimization_results <- data.frame(
  Best_CP = best_cp,
  Cross_Validation_Error = best_cv_error,
  Original_Nodes = nrow(tree_model$frame),
  Pruned_Nodes = nrow(pruned_tree$frame),
  Original_Splits = sum(tree_model$frame$var != "<leaf>"),
  Pruned_Splits = sum(pruned_tree$frame$var != "<leaf>")
)

print(tree_optimization_results)

write.csv(
  tree_optimization_results,
  file.path(
    results_path,
    "10_decision_tree_optimization.csv"
  ),
  row.names = FALSE
)

cat("\nOptimization results exported successfully!\n")

# Graph 06 - Decision Tree Visualization

library(rpart.plot)

rpart.plot(
  pruned_tree,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE,
  box.palette = "RdYlGn",
  shadow.col = "grey",
  roundint = FALSE,
  main = "Decision Tree - Customer Churn Prediction"
)

# Save Decision Tree Graph

png(
  filename = file.path(
    graphs_path,
    "06_decision_tree_model.png"
  ),
  width = 3600,
  height = 2400,
  res = 300
)

rpart.plot(
  pruned_tree,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE,
  box.palette = "RdYlGn",
  shadow.col = "grey",
  roundint = FALSE,
  main = "Decision Tree - Customer Churn Prediction"
)

dev.off()

cat("\nDecision Tree graph saved successfully!\n")

# Decision Tree Variable Importance

tree_importance <- data.frame(
  Variable = names(pruned_tree$variable.importance),
  Importance = as.numeric(
    pruned_tree$variable.importance
  )
)

tree_importance <- tree_importance[
  order(-tree_importance$Importance),
]

tree_importance$Importance_Percentage <-
  tree_importance$Importance /
  sum(tree_importance$Importance) * 100

cat("\n===== DECISION TREE VARIABLE IMPORTANCE =====\n")

print(tree_importance)

# Graph 07 - Decision Tree Variable Importance

graph07 <- ggplot(
  tree_importance,
  aes(
    x = reorder(Variable, Importance_Percentage),
    y = Importance_Percentage
  )
) +
  geom_col(
    fill = "#2563EB",
    width = 0.7
  ) +
  geom_text(
    aes(
      label = paste0(
        round(Importance_Percentage, 1),
        "%"
      )
    ),
    hjust = -0.15,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.2))
  ) +
  labs(
    title = "Decision Tree Variable Importance",
    subtitle = "Relative importance of customer churn predictors",
    x = "Predictor Variable",
    y = "Relative Importance (%)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

print(graph07)

ggsave(
  filename = file.path(
    graphs_path,
    "07_decision_tree_variable_importance.png"
  ),
  plot = graph07,
  width = 10,
  height = 7,
  dpi = 300
)

cat("\nVariable importance graph saved successfully!\n")

write.csv(
  tree_importance,
  file.path(
    results_path,
    "11_decision_tree_variable_importance.csv"
  ),
  row.names = FALSE
)

cat("\nVariable importance results exported successfully!\n")


# Decision Tree Customer Churn Prediction

tree_probability <- predict(
  pruned_tree,
  newdata = tree_test,
  type = "prob"
)[, "Yes"]

stopifnot(all(is.finite(tree_probability)))

tree_prediction <- factor(
  ifelse(tree_probability >= 0.5, "Yes", "No"),
  levels = c("No", "Yes")
)

tree_results <- data.frame(
  Actual_Churn = tree_test$Churn,
  Predicted_Probability = tree_probability,
  Predicted_Churn = tree_prediction
)

cat("\n===== DECISION TREE PREDICTIONS =====\n")

print(head(tree_results, 10))

cat("\nTotal Predictions:", nrow(tree_results), "\n")

cat("\nPredicted Churn Distribution:\n")

print(table(tree_prediction))

cat("\nPrediction Percentages:\n")

print(round(prop.table(table(tree_prediction)) * 100, 2))


# Export Decision Tree Predictions

write.csv(
  tree_results,
  file.path(
    results_path,
    "12_decision_tree_predictions.csv"
  ),
  row.names = FALSE
)

cat("\nDecision Tree predictions exported successfully!\n")

# Decision Tree Confusion Matrix

tree_cm <- caret::confusionMatrix(
  data = tree_prediction,
  reference = tree_test$Churn,
  positive = "Yes"
)

cat("\n===== DECISION TREE CONFUSION MATRIX =====\n")

print(tree_cm)

# Decision Tree Evaluation Metrics

tree_metrics <- data.frame(
  Model = "Decision Tree",
  Accuracy = unname(tree_cm$overall["Accuracy"]),
  Precision = unname(tree_cm$byClass["Precision"]),
  Recall = unname(tree_cm$byClass["Recall"]),
  F1_Score = unname(tree_cm$byClass["F1"]),
  Sensitivity = unname(tree_cm$byClass["Sensitivity"]),
  Specificity = unname(tree_cm$byClass["Specificity"])
)

cat("\n===== DECISION TREE EVALUATION METRICS =====\n")

print(tree_metrics)

cat("\n===== EVALUATION METRICS AS PERCENTAGES =====\n")

print(round(tree_metrics[, -1] * 100, 2))

# Export Decision Tree Evaluation Results

write.csv(
  as.data.frame(tree_cm$table),
  file.path(
    results_path,
    "13_decision_tree_confusion_matrix.csv"
  ),
  row.names = FALSE
)

write.csv(
  tree_metrics,
  file.path(
    results_path,
    "14_decision_tree_evaluation_metrics.csv"
  ),
  row.names = FALSE
)

cat("\nDecision Tree evaluation exported successfully!\n")

# Decision Tree ROC and AUC

tree_roc <- pROC::roc(
  response = tree_results$Actual_Churn,
  predictor = tree_results$Predicted_Probability,
  levels = c("No", "Yes"),
  direction = "<"
)

tree_auc <- as.numeric(pROC::auc(tree_roc))

cat("\n===== DECISION TREE ROC AND AUC =====\n")

cat("AUC Value:", round(tree_auc, 4), "\n")

cat("AUC Percentage:",
    round(tree_auc * 100, 2), "%\n")

print(tree_roc)

# Graph 08 - Decision Tree ROC Curve

graph08 <- pROC::ggroc(
  tree_roc,
  legacy.axes = TRUE,
  colour = "#16A34A",
  linewidth = 1.3
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  labs(
    title = "Decision Tree ROC Curve",
    subtitle = paste(
      "Area Under the Curve (AUC):",
      round(tree_auc, 4)
    ),
    x = "False Positive Rate",
    y = "True Positive Rate"
  ) +
  coord_equal() +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

print(graph08)

ggsave(
  filename = file.path(
    graphs_path,
    "08_decision_tree_roc_curve.png"
  ),
  plot = graph08,
  width = 8,
  height = 7,
  dpi = 300
)
# Export Decision Tree AUC Results

tree_auc_results <- data.frame(
  Model = "Decision Tree",
  AUC = tree_auc,
  AUC_Percentage = tree_auc * 100
)

print(tree_auc_results)

write.csv(
  tree_auc_results,
  file.path(
    results_path,
    "15_decision_tree_auc_results.csv"
  ),
  row.names = FALSE
)

cat("\nDecision Tree AUC results exported successfully!\n")