source("R/member 03/01_setup.R")

scaled_data <- readRDS(
  file.path(
    results_path,
    "scaled_clustering_data.rds"
  )
)

final_model <- readRDS(
  file.path(
    results_path,
    "final_kmeans_model.rds"
  )
)

churn_data <- read.csv(
  file.path(
    results_path,
    "16_Customer_Segments.csv"
  )
)

stopifnot(
  nrow(churn_data) == nrow(scaled_data),
  all(as.character(churn_data$Cluster) ==
        as.character(final_model$cluster))
)

set.seed(123)



set.seed(123)

model_k2 <- final_model

model_k4 <- kmeans(
  scaled_data,
  centers = 4,
  nstart = 25,
  iter.max = 100
)

evaluation_distance <- dist(scaled_data)
evaluate_model <- function(model, k) {
  
  sil <- cluster::silhouette(
    model$cluster,
    evaluation_distance
  )
  
  data.frame(
    Clusters = k,
    WCSS = model$tot.withinss,
    Between_SS = model$betweenss,
    Explained_Variance =
      model$betweenss / model$totss * 100,
    Average_Silhouette = mean(sil[, 3])
  )
}

model_comparison <- rbind(
  evaluate_model(model_k2, 2),
  evaluate_model(model_k4, 4)
)

cat("\n===== K-MEANS MODEL COMPARISON =====\n")
print(round(model_comparison, 4))


comparison_long <- model_comparison %>%
  select(
    Clusters,
    Explained_Variance,
    Average_Silhouette
  ) %>%
  pivot_longer(
    cols = -Clusters,
    names_to = "Metric",
    values_to = "Value"
  )

comparison_long$Clusters <- factor(
  comparison_long$Clusters
)

model_comparison_plot <- ggplot(
  comparison_long,
  aes(
    x = Clusters,
    y = Value,
    fill = Clusters
  )
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = round(Value, 4)),
    vjust = -0.5,
    size = 5
  ) +
  facet_wrap(
    ~ Metric,
    scales = "free_y"
  ) +
  scale_fill_manual(
    values = c("#2563EB", "#F59E0B")
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "K-means Model Performance Comparison",
    subtitle = "Comparison of K = 2 and K = 4",
    x = "Number of Clusters",
    y = "Metric Value"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    legend.position = "none"
  )

print(model_comparison_plot)

ggsave(
  file.path(
    graphs_path,
    "12_Kmeans_Model_Comparison.png"
  ),
  plot = model_comparison_plot,
  width = 12,
  height = 7,
  dpi = 300
)


seed_values <- seq(100, 1000, by = 100)

stability_scores <- numeric(
  length(seed_values)
)

for (i in seq_along(seed_values)) {
  
  set.seed(seed_values[i])
  
  repeated_model <- kmeans(
    scaled_data,
    centers = 2,
    nstart = 25,
    iter.max = 100
  )
  
  stability_scores[i] <-
    mclust::adjustedRandIndex(
      final_model$cluster,
      repeated_model$cluster
    )
}

stability_results <- data.frame(
  Seed = seed_values,
  Adjusted_Rand_Index = stability_scores
)

cat("\n===== CLUSTER STABILITY ANALYSIS =====\n")
print(stability_results)

cat(
  "\nAverage ARI Score:",
  round(mean(stability_scores), 4),
  "\n"
)

cat(
  "Minimum ARI Score:",
  round(min(stability_scores), 4),
  "\n"
)


stability_plot <- ggplot(
  stability_results,
  aes(
    x = factor(Seed),
    y = Adjusted_Rand_Index
  )
) +
  geom_col(
    fill = "#2563EB",
    width = 0.65
  ) +
  geom_text(
    aes(
      label = round(
        Adjusted_Rand_Index, 4
      )
    ),
    vjust = -0.5,
    size = 4
  ) +
  coord_cartesian(
    ylim = c(
      min(0, min(stability_scores)),
      1.1
    )
  ) +
  labs(
    title = "K-means Cluster Stability Analysis",
    subtitle = "Evaluation Across 10 Random Seeds",
    x = "Random Seed",
    y = "Adjusted Rand Index"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    )
  )

print(stability_plot)

ggsave(
  file.path(
    graphs_path,
    "13_Cluster_Stability_Analysis.png"
  ),
  plot = stability_plot,
  width = 12,
  height = 7,
  dpi = 300
)

reduced_data <- scaled_data[
  ,
  c("tenure", "MonthlyCharges"),
  drop = FALSE
]

set.seed(123)

reduced_model <- kmeans(
  reduced_data,
  centers = 2,
  nstart = 25,
  iter.max = 100
)

sensitivity_ari <- mclust::adjustedRandIndex(
  final_model$cluster,
  reduced_model$cluster
)

reduced_distance <- dist(reduced_data)

reduced_silhouette <- cluster::silhouette(
  reduced_model$cluster,
  reduced_distance
)

sensitivity_results <- data.frame(
  Model = c(
    "Original Three Variables",
    "Reduced Two Variables"
  ),
  Variables = c(3, 2),
  Average_Silhouette = c(
    model_comparison$Average_Silhouette[1],
    mean(reduced_silhouette[, 3])
  ),
  ARI_Against_Original = c(
    1,
    sensitivity_ari
  )
)

cat("\n===== SENSITIVITY ANALYSIS =====\n")
print(sensitivity_results)

cat(
  "\nARI Between Original and Reduced Models:",
  round(sensitivity_ari, 4),
  "\n"
)


write.csv(
  model_comparison,
  file.path(
    results_path,
    "20_Kmeans_Model_Comparison.csv"
  ),
  row.names = FALSE
)

write.csv(
  stability_results,
  file.path(
    results_path,
    "21_Cluster_Stability_Results.csv"
  ),
  row.names = FALSE
)

write.csv(
  sensitivity_results,
  file.path(
    results_path,
    "22_Sensitivity_Analysis.csv"
  ),
  row.names = FALSE
)

rm(
  evaluation_distance,
  reduced_distance,
  reduced_silhouette
)

gc()

cat(
  "\nAdvanced clustering evaluation completed successfully.\n"
)