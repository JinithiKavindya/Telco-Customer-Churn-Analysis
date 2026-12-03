required_packages <- c(
  "tidyverse",
  "ggplot2",
  "cluster",
  "factoextra",
  "scales",
  "mclust"
)

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}
library(tidyverse)
library(ggplot2)
library(cluster)
library(factoextra)
library(scales)
library(mclust)

dataset_path <- "data/cleaned telco churn.csv"

graphs_path <- "outputs/Output member 3/Graphs"

results_path <- "outputs/Output member 3/Results"

screenshots_path <- "outputs/Output member 3/Screenshots"

set.seed(123)

cat("\n===== MEMBER 03 PROJECT SETUP =====\n")

cat("Dataset Available:",
    file.exists(dataset_path), "\n")

cat("Graphs Folder:",
    dir.exists(graphs_path), "\n")

cat("Results Folder:",
    dir.exists(results_path), "\n")

cat("Screenshots Folder:",
    dir.exists(screenshots_path), "\n")

cat("\n===== PACKAGE VALIDATION =====\n")

print(
  sapply(
    required_packages,
    requireNamespace,
    quietly = TRUE
  )
)