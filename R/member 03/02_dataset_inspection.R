source("R/member 03/01_setup.R")

churn_data <- read.csv(
  dataset_path,
  stringsAsFactors = FALSE
)

View(churn_data)

cat("\n===== DATASET OVERVIEW =====\n")

cat("Number of Customers:", nrow(churn_data), "\n")

cat("Number of Variables:", ncol(churn_data), "\n")

cat("\n===== COLUMN NAMES =====\n")

print(names(churn_data))


cat("\n===== DATASET STRUCTURE =====\n")
str(churn_data)


numeric_columns <- names(churn_data)[
  sapply(churn_data, is.numeric)
]
cat("\n===== NUMERICAL VARIABLES =====\n")
print(numeric_columns)

cat("\n===== NUMERICAL SUMMARY =====\n")
print(summary(churn_data[numeric_columns]))


cat("\n===== DATA QUALITY VERIFICATION =====\n")

cat("Total Missing Values:",
    sum(is.na(churn_data)), "\n")
cat("Duplicate Rows:",
    sum(duplicated(churn_data)), "\n")


dataset_summary <- data.frame(
  Variable = names(churn_data),
  Data_Type = sapply(
    churn_data,
    function(x) paste(class(x), collapse = ", ")
  ),
  Missing_Values = sapply(
    churn_data,
    function(x) sum(is.na(x))
  ),
  Unique_Values = sapply(
    churn_data,
    function(x) length(unique(x))
  )
)

print(dataset_summary)

write.csv(
  dataset_summary,
  file.path(results_path, "01_Dataset_Inspection.csv"),
  row.names = FALSE
)