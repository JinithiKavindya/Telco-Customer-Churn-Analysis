source("R/member 03/01_setup.R")

churn_data <- read.csv(
  dataset_path,
  stringsAsFactors = FALSE
)

print(names(churn_data))


selected_variables <- c(
  "tenure",
  "MonthlyCharges",
  "TotalCharges",
  "num_addon_services"
)

stopifnot(
  all(selected_variables %in% names(churn_data))
)

clustering_data <- churn_data[, selected_variables]

stopifnot(
  all(sapply(clustering_data, is.numeric)),
  all(is.finite(as.matrix(clustering_data)))
)

cat("\n===== SELECTED CLUSTERING VARIABLES =====\n")

print(names(clustering_data))

cat("\n===== STATISTICAL SUMMARY =====\n")

print(summary(clustering_data))


correlation_matrix <- cor(clustering_data)
cat("\n===== CORRELATION MATRIX =====\n")
print(round(correlation_matrix, 3))


correlation_df <- as.data.frame(
  as.table(correlation_matrix)
)

correlation_plot <- ggplot(
  correlation_df,
  aes(x = Var1, y = Var2, fill = Freq)
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = round(Freq, 2)),
    size = 5
  ) +
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Correlation Heatmap",
    subtitle = "Candidate Customer Segmentation Variables",
    x = NULL,
    y = NULL,
    fill = "Correlation"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    plot.title = element_text(
      face = "bold",
      size = 16
    )
  )

print(correlation_plot)

ggsave(
  filename = file.path(
    graphs_path,
    "01_Correlation_Heatmap.png"
  ),
  plot = correlation_plot,
  width = 9,
  height = 7,
  dpi = 300
)

write.csv(
  correlation_matrix,
  file.path(
    results_path,
    "02_Correlation_Matrix.csv"
  ),
  row.names = TRUE
)


final_variables <- c(
  "tenure",
  "MonthlyCharges",
  "num_addon_services"
)

final_clustering_data <- churn_data[, final_variables]

cat("\n===== FINAL CLUSTERING VARIABLES =====\n")
print(names(final_clustering_data))

cat("\n===== FINAL DATASET DIMENSIONS =====\n")
print(dim(final_clustering_data))

cat("\n===== FINAL DATA SUMMARY =====\n")
print(summary(final_clustering_data))


stopifnot(
  all(is.finite(as.matrix(final_clustering_data))),
  all(sapply(final_clustering_data, sd) > 0)
)

scaled_data <- scale(final_clustering_data)
cat("\n===== STANDARDIZED DATA =====\n")
print(head(scaled_data))

cat("\n===== MEAN AFTER STANDARDIZATION =====\n")
print(round(colMeans(scaled_data), 6))

cat("\n===== STANDARD DEVIATION AFTER STANDARDIZATION =====\n")
print(round(apply(scaled_data, 2, sd), 6))


write.csv(
  final_clustering_data,
  file.path(
    results_path,
    "03_Final_Clustering_Data.csv"
  ),
  row.names = FALSE
)

write.csv(
  scaled_data,
  file.path(
    results_path,
    "04_Standardized_Clustering_Data.csv"
  ),
  row.names = FALSE
)

saveRDS(
  scaled_data,
  file.path(
    results_path,
    "scaled_clustering_data.rds"
  )
)

cat("\nClustering preparation completed successfully.\n")