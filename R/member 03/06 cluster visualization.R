source("R/member 03/01_setup.R")

scaled_data <- readRDS(
  file.path(results_path,
            "scaled_clustering_data.rds")
)

final_model <- readRDS(
  file.path(results_path,
            "final_kmeans_model.rds")
)

churn_data <- read.csv(
  file.path(results_path,
            "09_Clustered_Customer_Data.csv")
)

cluster_distribution <- read.csv(
  file.path(results_path,
            "08_Customer_Cluster_Distribution.csv")
)

churn_data$Cluster <- factor(churn_data$Cluster)

cluster_distribution$Cluster <- factor(
  cluster_distribution$Cluster
)

stopifnot(
  nrow(churn_data) == nrow(scaled_data),
  all(as.character(churn_data$Cluster) ==
        as.character(final_model$cluster))
)


distribution_plot <- ggplot(
  cluster_distribution,
  aes(
    x = Cluster,
    y = Customers,
    fill = Cluster
  )
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(
      label = paste0(
        Customers,
        " (",
        Percentage,
        "%)"
      )
    ),
    vjust = -0.5,
    size = 5
  ) +
  scale_fill_manual(
    values = c("#2563EB", "#F59E0B")
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Customer Cluster Distribution",
    subtitle = "K-means Customer Segmentation",
    x = "Customer Cluster",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    legend.position = "none"
  )

print(distribution_plot)

ggsave(
  file.path(
    graphs_path,
    "05_Customer_Cluster_Distribution.png"
  ),
  plot = distribution_plot,
  width = 9,
  height = 6,
  dpi = 300
)


pca_model <- prcomp(
  scaled_data,
  center = FALSE,
  scale. = FALSE
)

pca_data <- data.frame(
  PC1 = pca_model$x[, 1],
  PC2 = pca_model$x[, 2],
  Cluster = factor(final_model$cluster)
)

pca_variance <- (
  pca_model$sdev^2 /
    sum(pca_model$sdev^2)
) * 100

pca_plot <- ggplot(
  pca_data,
  aes(
    x = PC1,
    y = PC2,
    color = Cluster
  )
) +
  geom_point(
    alpha = 0.45,
    size = 1.5
  ) +
  scale_color_manual(
    values = c("#2563EB", "#F59E0B")
  ) +
  labs(
    title = "PCA Customer Cluster Visualization",
    subtitle = "K-means Clustering with K = 2",
    x = paste0(
      "PC1 (",
      round(pca_variance[1], 2),
      "%)"
    ),
    y = paste0(
      "PC2 (",
      round(pca_variance[2], 2),
      "%)"
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    legend.position = "bottom"
  )

print(pca_plot)

ggsave(
  file.path(
    graphs_path,
    "06_PCA_Cluster_Visualization.png"
  ),
  plot = pca_plot,
  width = 10,
  height = 7,
  dpi = 300
)

final_distance <- dist(scaled_data)

final_silhouette <- cluster::silhouette(
  final_model$cluster,
  final_distance
)

final_silhouette_plot <- factoextra::fviz_silhouette(
  final_silhouette,
  palette = c("#2563EB", "#F59E0B"),
  print.summary = TRUE
) +
  labs(
    title = "Final K-means Silhouette Plot",
    subtitle = "Customer Segmentation with K = 2"
  ) +
  theme_minimal()

print(final_silhouette_plot)

ggsave(
  file.path(
    graphs_path,
    "07_Final_Silhouette_Plot.png"
  ),
  plot = final_silhouette_plot,
  width = 10,
  height = 7,
  dpi = 300
)


pca_summary <- data.frame(
  Component = paste0(
    "PC",
    seq_along(pca_variance)
  ),
  Explained_Variance = pca_variance
)

write.csv(
  pca_summary,
  file.path(
    results_path,
    "11_PCA_Variance_Results.csv"
  ),
  row.names = FALSE
)

write.csv(
  as.data.frame(final_silhouette),
  file.path(
    results_path,
    "12_Final_Silhouette_Results.csv"
  ),
  row.names = FALSE
)

rm(final_distance)
gc()
cat("\nCluster visualization completed successfully.\n")