source("R/member 03/01_setup.R")

scaled_data <- readRDS(
  file.path(
    results_path,
    "scaled_clustering_data.rds"
  )
)

print(dim(scaled_data))


set.seed(123)

wcss <- numeric(10)

for (k in 1:10) {
  model <- kmeans(
    scaled_data,
    centers = k,
    nstart = 25,
    iter.max = 100
  )
  wcss[k] <- model$tot.withinss
}

elbow_results <- data.frame(
  Clusters = 1:10,
  WCSS = wcss
)

cat("\n===== ELBOW METHOD RESULTS =====\n")
print(elbow_results)


elbow_plot <- ggplot(
  elbow_results,
  aes(x = Clusters, y = WCSS)
) +
  geom_line(
    color = "#2563EB",
    linewidth = 1.2
  ) +
  geom_point(
    color = "#DC2626",
    size = 4
  ) +
  scale_x_continuous(
    breaks = 1:10
  ) +
  labs(
    title = "Elbow Method for Optimal Clusters",
    subtitle = "K-means Customer Segmentation",
    x = "Number of Clusters (K)",
    y = "Within-Cluster Sum of Squares"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    axis.title = element_text(
      face = "bold"
    )
  )

print(elbow_plot)


ggsave(
  filename = file.path(
    graphs_path,
    "02_Elbow_Method.png"
  ),
  plot = elbow_plot,
  width = 10,
  height = 7,
  dpi = 300
)

write.csv(
  elbow_results,
  file.path(
    results_path,
    "05_Elbow_Method_Results.csv"
  ),
  row.names = FALSE
)

cat("\nElbow Method analysis completed.\n")

set.seed(123)
distance_matrix <- dist(scaled_data)
silhouette_scores <- numeric(9)

for (k in 2:10) {
  model <- kmeans(
    scaled_data,
    centers = k,
    nstart = 25,
    iter.max = 100
  )
  
  sil <- cluster::silhouette(
    model$cluster,
    distance_matrix
  )
  
  silhouette_scores[k - 1] <- mean(
    sil[, 3]
  )
}

silhouette_results <- data.frame(
  Clusters = 2:10,
  Average_Silhouette = silhouette_scores
)

cat("\n===== SILHOUETTE ANALYSIS RESULTS =====\n")
print(silhouette_results)


best_k_silhouette <- silhouette_results$Clusters[
  which.max(silhouette_results$Average_Silhouette)
]
best_silhouette_score <- max(
  silhouette_results$Average_Silhouette
)

cat("\n===== BEST SILHOUETTE RESULT =====\n")
cat("Best Number of Clusters:",
    best_k_silhouette, "\n")

cat("Highest Silhouette Score:",
    round(best_silhouette_score, 4), "\n")


silhouette_plot <- ggplot(
  silhouette_results,
  aes(
    x = Clusters,
    y = Average_Silhouette
  )
) +
  geom_line(
    color = "#2563EB",
    linewidth = 1.2
  ) +
  geom_point(
    color = "#16A34A",
    size = 4
  ) +
  geom_vline(
    xintercept = best_k_silhouette,
    linetype = "dashed",
    color = "#DC2626"
  ) +
  scale_x_continuous(
    breaks = 2:10
  ) +
  labs(
    title = "Silhouette Analysis",
    subtitle = "Evaluation of Optimal Customer Clusters",
    x = "Number of Clusters (K)",
    y = "Average Silhouette Score"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    axis.title = element_text(
      face = "bold"
    )
  )

print(silhouette_plot)

write.csv(
  silhouette_results,
  file.path(
    results_path,
    "06_Silhouette_Analysis_Results.csv"
  ),
  row.names = FALSE
)

ggsave(
  filename = file.path(
    graphs_path,
    "03_Silhouette_Analysis.png"
  ),
  plot = silhouette_plot,
  width = 10,
  height = 7,
  dpi = 300
)

rm(distance_matrix, sil)
gc()
cat("\nSilhouette Analysis completed successfully.\n")


cluster_comparison <- merge(
  elbow_results,
  silhouette_results,
  by = "Clusters"
)

cluster_comparison$WCSS <- round(
  cluster_comparison$WCSS, 2
)

cluster_comparison$Average_Silhouette <- round(
  cluster_comparison$Average_Silhouette, 4
)

cat("\n===== CLUSTER COMPARISON =====\n")

print(cluster_comparison)

cat("\n===== OPTIMAL CLUSTER ANALYSIS =====\n")

cat("Elbow Method Candidates: K = 3 or K = 4\n")

cat("Best Silhouette K:",
    best_k_silhouette, "\n")

cat("Highest Silhouette Score:",
    round(best_silhouette_score, 4), "\n")


combined_plot <- gridExtra::arrangeGrob(
  elbow_plot,
  silhouette_plot,
  ncol = 2
)

grid::grid.newpage()
grid::grid.draw(combined_plot)


write.csv(
  cluster_comparison,
  file.path(
    results_path,
    "07_Optimal_Cluster_Comparison.csv"
  ),
  row.names = FALSE
)

ggsave(
  filename = file.path(
    graphs_path,
    "04_Combined_Cluster_Analysis.png"
  ),
  plot = combined_plot,
  width = 16,
  height = 7,
  dpi = 300
)

cat("\nCluster comparison completed successfully.\n")
