source("R/member 02/01_setup.R")

telco <- read.csv(
  dataset_path,
  check.names = FALSE
)

cat("\n===== DATASET DIMENSIONS =====\n")
print(dim(telco))

cat("\n===== NUMBER OF ROWS =====\n")
print(nrow(telco))

cat("\n===== NUMBER OF COLUMNS =====\n")
print(ncol(telco))

cat("\n===== COLUMN NAMES =====\n")
print(names(telco))

cat("\n===== DATASET STRUCTURE =====\n")
str(telco)

cat("\n===== FIRST SIX RECORDS =====\n")
print(head(telco))

cat("\n===== DATASET SUMMARY =====\n")
print(summary(telco))