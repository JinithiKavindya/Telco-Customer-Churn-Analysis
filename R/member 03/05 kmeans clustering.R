source("R/member 03/01_setup.R")

churn_data <- read.csv(
  dataset_path,
  stringsAsFactors = FALSE
)

scaled_data <- readRDS(
  file.path(
    results_path,
    "scaled_clustering_data.rds"
  )
)

stopifnot(nrow(churn_data) == nrow(scaled_data))

optimal_k <- 2

set.seed(123)


final_model <- kmeans(
  scaled_data,
  centers = optimal_k,
  nstart = 25,
  iter.max = 100
)

cat("\n===== FINAL K-MEANS MODEL =====\n")

print(final_model)


churn_data$Cluster <- factor(
  final_model$cluster
)

cluster_distribution <- data.frame(
  Cluster = names(table(churn_data$Cluster)),
  Customers = as.integer(table(churn_data$Cluster))
)

cluster_distribution$Percentage <- round(
  cluster_distribution$Customers /
    sum(cluster_distribution$Customers) * 100,
  2
)

cat("\n===== CUSTOMER CLUSTER DISTRIBUTION =====\n")
print(cluster_distribution)

cat("\nTotal Customers:",
    sum(cluster_distribution$Customers), "\n")

total_ss <- final_model$totss

within_ss <- final_model$tot.withinss

between_ss <- final_model$betweenss

explained_variance <- (
  between_ss / total_ss
) * 100

cat("\n===== K-MEANS MODEL EVALUATION =====\n")

cat("Number of Clusters:", optimal_k, "\n")

cat("Total Sum of Squares:",
    round(total_ss, 2), "\n")

cat("Within-Cluster Sum of Squares:",
    round(within_ss, 2), "\n")

cat("Between-Cluster Sum of Squares:",
    round(between_ss, 2), "\n")

cat("Explained Variance:",
    round(explained_variance, 2), "%\n")


write.csv(
  cluster_distribution,
  file.path(
    results_path,
    "08_Customer_Cluster_Distribution.csv"
  ),
  row.names = FALSE
)

write.csv(
  churn_data,
  file.path(
    results_path,
    "09_Clustered_Customer_Data.csv"
  ),
  row.names = FALSE
)

write.csv(
  final_model$centers,
  file.path(
    results_path,
    "10_Standardized_Cluster_Centers.csv"
  )
)

saveRDS(
  final_model,
  file.path(
    results_path,
    "final_kmeans_model.rds"
  )
)

cat("\nFinal K-means model completed successfully.\n")