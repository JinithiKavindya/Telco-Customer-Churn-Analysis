# Classification Model Comparison

library(ggplot2)
library(tidyr)

logistic_eval <- read.csv(
  file.path(results_path,
            "08_logistic_evaluation_metrics.csv")
)

tree_eval <- read.csv(
  file.path(results_path,
            "14_decision_tree_evaluation_metrics.csv")
)

common_metrics <- c(
  "Model",
  "Accuracy",
  "Precision",
  "Recall",
  "F1_Score",
  "Specificity"
)

model_comparison <- rbind(
  logistic_eval[, common_metrics],
  tree_eval[, common_metrics]
)

model_comparison$AUC <- c(
  read.csv(file.path(
    results_path,
    "09_logistic_auc_results.csv"
  ))$AUC,
  read.csv(file.path(
    results_path,
    "15_decision_tree_auc_results.csv"
  ))$AUC
)

cat("\n===== CLASSIFICATION MODEL COMPARISON =====\n")

print(model_comparison)

comparison_percentage <- model_comparison

comparison_percentage[, -1] <-
  round(comparison_percentage[, -1] * 100, 2)

cat("\n===== MODEL COMPARISON PERCENTAGES =====\n")

print(comparison_percentage)


# Graph 09 - Classification Model Comparison

comparison_long <- pivot_longer(
  model_comparison,
  cols = -Model,
  names_to = "Metric",
  values_to = "Score"
)

graph09 <- ggplot(
  comparison_long,
  aes(
    x = Metric,
    y = Score * 100,
    fill = Model
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = paste0(round(Score * 100, 1), "%")),
    position = position_dodge(width = 0.8),
    vjust = -0.4,
    size = 3.2
  ) +
  scale_fill_manual(
    values = c(
      "Logistic Regression" = "#2563EB",
      "Decision Tree" = "#16A34A"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 110),
    breaks = seq(0, 100, 20)
  ) +
  labs(
    title = "Classification Model Performance Comparison",
    subtitle = "Logistic Regression vs Decision Tree",
    x = "Evaluation Metric",
    y = "Performance (%)",
    fill = "Classification Model"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(graph09)

# Save Model Comparison Graph

ggsave(
  filename = file.path(
    graphs_path,
    "09_classification_model_comparison.png"
  ),
  plot = graph09,
  width = 12,
  height = 7,
  dpi = 300
)

# Export Model Comparison Results

write.csv(
  model_comparison,
  file.path(
    results_path,
    "16_classification_model_comparison.csv"
  ),
  row.names = FALSE
)

cat("\nModel comparison exported successfully!\n")