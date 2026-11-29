
# Member 01: DATA PREPARATION AND VISUALIZATION
# Install packages
required_packages <- c("tidyverse")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

# Load package

library(tidyverse)

# Create output folders

dir.create("outputs/member01",
           recursive = TRUE,
           showWarnings = FALSE)

dir.create("data",
           recursive = TRUE,
           showWarnings = FALSE)


input_file <- "C:\\Users\\thara\\OneDrive\\Attachments\\Desktop\\Telecom Customer Churn Project\\data\\Telco-Customer-Churn.csv.xlsx"

cat("Setup completed successfully!")

# Check CSV file location
file.exists(input_file)

library(readr)
guess_encoding(input_file)

print(input_file)

file.info(input_file)

list.files("data")

install.packages("readxl")
library(readxl)

#IMPORT DATA

# Check whether dataset exists

if (!file.exists(input_file)) {
  stop("CSV file not found. Check the data folder.")
}

# Import Excel Dataset
  
  telco_raw <- read_excel(input_file)

# Convert to data frame
telco_raw <- as.data.frame(telco_raw)

# Display first six rows

head(telco_raw)

# Step 03: Data Understanding

# dimensions

dim(telco_raw)

# No. of rows

nrow(telco_raw)

# Number of columns

ncol(telco_raw)

# Column names

names(telco_raw)

# Data structure

str(telco_raw)

# Statistical summary

summary(telco_raw)





# Step - 4: Validate Columns

required_columns <- c(
  "customerID", "gender", "SeniorCitizen",
  "Partner", "Dependents", "tenure",
  "PhoneService", "MultipleLines",
  "InternetService", "OnlineSecurity",
  "OnlineBackup", "DeviceProtection",
  "TechSupport", "StreamingTV",
  "StreamingMovies", "Contract",
  "PaperlessBilling", "PaymentMethod",
  "MonthlyCharges", "TotalCharges", "Churn"
)

missing_columns <- setdiff(
  required_columns,
  names(telco_raw)
)

if (length(missing_columns) > 0) {
  stop("Some required columns are missing.")
} else {
  cat("All required columns are available.")
}

# STEP 05: DATA QUALITY CHECKS

# Missing values before cleaning

missing_before <- data.frame(
  variable = names(telco_raw),
  missing_count = sapply(
    telco_raw,
    function(x) sum(is.na(x))
  ),
  missing_percent = round(
    sapply(
      telco_raw,
      function(x) mean(is.na(x)) * 100
    ), 2
  )
)

print(missing_before)

write.csv(
  missing_before,
  "outputs/member01/missing_values_before_cleaning.csv",
  row.names = FALSE
)

# Duplicate customer IDs

duplicate_customer_ids <- telco_raw %>%
  count(customerID, name = "number_of_records") %>%
  filter(number_of_records > 1)

print(duplicate_customer_ids)

write.csv(
  duplicate_customer_ids,
  "outputs/member01/duplicate_customer_ids.csv",
  row.names = FALSE
)

# Exact duplicate rows

exact_duplicate_count <- sum(
  duplicated(telco_raw)
)

cat(
  "Exact duplicate rows:",
  exact_duplicate_count
)

# STEP 06: DATA CLEANING

telco_clean <- telco_raw

# Convert TotalCharges to numeric

telco_clean$TotalCharges <- trimws(
  as.character(telco_clean$TotalCharges)
)

telco_clean$TotalCharges[
  telco_clean$TotalCharges == ""
] <- NA

telco_clean$TotalCharges <- as.numeric(
  telco_clean$TotalCharges
)

# Convert numeric variables

telco_clean$tenure <- as.numeric(
  telco_clean$tenure
)

telco_clean$MonthlyCharges <- as.numeric(
  telco_clean$MonthlyCharges
)

telco_clean$SeniorCitizen <- as.numeric(
  telco_clean$SeniorCitizen
)

# Handle missing TotalCharges

zero_tenure_missing <- is.na(
  telco_clean$TotalCharges
) &
  !is.na(telco_clean$tenure) &
  telco_clean$tenure == 0

telco_clean$TotalCharges[
  zero_tenure_missing
] <- 0

if (any(is.na(telco_clean$TotalCharges))) {
  median_total <- median(
    telco_clean$TotalCharges,
    na.rm = TRUE
  )
  
  telco_clean$TotalCharges[
    is.na(telco_clean$TotalCharges)
  ] <- median_total
}

# Remove duplicate customer IDs

rows_before_duplicates <- nrow(telco_clean)

telco_clean <- telco_clean %>%
  distinct(customerID, .keep_all = TRUE)

rows_removed_duplicates <-
  rows_before_duplicates - nrow(telco_clean)

cat(
  "Rows removed:",
  rows_removed_duplicates
)

# Convert categorical variables to factors

categorical_columns <- c(
  "gender", "Partner", "Dependents",
  "PhoneService", "MultipleLines",
  "InternetService", "OnlineSecurity",
  "OnlineBackup", "DeviceProtection",
  "TechSupport", "StreamingTV",
  "StreamingMovies", "Contract",
  "PaperlessBilling", "PaymentMethod",
  "Churn"
)

telco_clean[categorical_columns] <- lapply(
  telco_clean[categorical_columns],
  factor
)

# Check missing values after cleaning

missing_after <- data.frame(
  variable = names(telco_clean),
  missing_count = sapply(
    telco_clean,
    function(x) sum(is.na(x))
  ),
  missing_percent = round(
    sapply(
      telco_clean,
      function(x) mean(is.na(x)) * 100
    ), 2
  )
)

print(missing_after)

write.csv(
  missing_after,
  "outputs/member01/missing_values_after_cleaning.csv",
  row.names = FALSE
)

# STEP 07: FEATURE ENGINEERING

# Count additional services

service_columns <- c(
  "OnlineSecurity",
  "OnlineBackup",
  "DeviceProtection",
  "TechSupport",
  "StreamingTV",
  "StreamingMovies"
)

telco_clean$num_addon_services <- rowSums(
  sapply(
    telco_clean[service_columns],
    function(x) as.character(x) == "Yes"
  ),
  na.rm = TRUE
)

# Create tenure groups

telco_clean$tenure_group <- cut(
  telco_clean$tenure,
  breaks = c(-Inf, 12, 24, 48, Inf),
  labels = c(
    "0-12 months",
    "13-24 months",
    "25-48 months",
    "Over 48 months"
  ),
  right = TRUE
)

# Create monthly charge bands

charge_quartiles <- quantile(
  telco_clean$MonthlyCharges,
  probs = c(0, 0.25, 0.50, 0.75, 1),
  na.rm = TRUE
)

charge_quartiles <- unique(charge_quartiles)

if (length(charge_quartiles) >= 3) {
  
  telco_clean$monthly_charge_band <- cut(
    telco_clean$MonthlyCharges,
    breaks = charge_quartiles,
    include.lowest = TRUE,
    labels = paste0(
      "Band_",
      seq_len(length(charge_quartiles) - 1)
    )
  )
  
} else {
  
  telco_clean$monthly_charge_band <- factor(
    "Single_band"
  )
}

# Display new features

head(
  telco_clean[
    c(
      "customerID",
      "num_addon_services",
      "tenure_group",
      "monthly_charge_band"
    )
  ]
)

# STEP 08: EXPLORATORY DATA ANALYSIS

# Churn frequency and percentage

churn_summary <- telco_clean %>%
  count(Churn, name = "customers") %>%
  mutate(
    percentage = round(
      customers / sum(customers) * 100,
      2
    )
  )

print(churn_summary)

write.csv(
  churn_summary,
  "outputs/member01/churn_summary.csv",
  row.names = FALSE
)

# Numeric summary

numeric_summary <- telco_clean %>%
  select(where(is.numeric)) %>%
  summary()

print(numeric_summary)

capture.output(
  numeric_summary,
  file = "outputs/member01/numeric_summary.txt"
)

# Churn by contract

contract_churn <- telco_clean %>%
  count(Contract, Churn) %>%
  group_by(Contract) %>%
  mutate(
    percentage = round(
      n / sum(n) * 100,
      2
    )
  ) %>%
  ungroup()

print(contract_churn)

write.csv(
  contract_churn,
  "outputs/member01/churn_by_contract.csv",
  row.names = FALSE
)

# GRAPH OUTPUT FOLDER

graph_dir <- file.path(
  getwd(),
  "outputs",
  "Output member 1",
  "Graphs"
)

dir.create(
  graph_dir,
  recursive = TRUE,
  showWarnings = FALSE
)
# GRAPH 01: CUSTOMER CHURN DISTRIBUTION

p1 <- ggplot(
  telco_clean,
  aes(x = Churn, fill = Churn)
) +
  geom_bar(width = 0.7) +
  scale_fill_manual(
    values = c("No" = "#3498DB", "Yes" = "#E74C3C")
  ) +
  labs(
    title = "Customer Churn Distribution",
    x = "Customer Churn Status",
    y = "Number of Customers"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "none"
  )

print(p1)

ggsave(
  filename = " Graph 01 churn distribution.png",
  plot = p1,
  path = graph_dir,
  width = 8,
  height = 5,
  dpi = 300
)

#Graph 2 Tenure Distribution by churn

p2 <- ggplot(
  telco_clean,
  aes(x = tenure, fill = Churn)
) +
  geom_histogram(
    bins = 30,
    alpha = 0.75,
    position = "identity"
  ) +
  scale_fill_manual(
    values = c("No" = "#3498DB", "Yes" = "#E74C3C")
  ) +
  labs(
    title = "Customer Tenure Distribution by Churn",
    x = "Tenure (Months)",
    y = "Number of Customers",
    fill = "Churn Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

print(p2)

ggsave(
  filename = "Graph 02 tenure by churn.png",
  plot = p2,
  path = graph_dir,
  width = 8,
  height = 5,
  dpi = 300
)


# Graph 3 Monthly Charges by churn

p3 <- ggplot(
  telco_clean,
  aes(x = Churn, y = MonthlyCharges, fill = Churn)
) +
  geom_boxplot(width = 0.6) +
  scale_fill_manual(
    values = c("No" = "#3498DB", "Yes" = "#E74C3C")
  ) +
  labs(
    title = "Monthly Charges by Churn Status",
    x = "Churn Status",
    y = "Monthly Charges"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "none"
  )

print(p3)

ggsave(
  filename = "Graph 03 monthly charges by churn.png",
  plot = p3,
  path = graph_dir,
  width = 8,
  height = 5,
  dpi = 300
)


#graph 4  Churn by Contact Type
p4 <- ggplot(
  contract_churn,
  aes(x = Contract, y = percentage, fill = Churn)
) +
  geom_col(position = "dodge") +
  scale_fill_manual(
    values = c("No" = "#3498DB", "Yes" = "#E74C3C")
  ) +
  labs(
    title = "Churn Percentage by Contract Type",
    x = "Contract Type",
    y = "Percentage (%)",
    fill = "Churn Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

print(p4)

ggsave(
  filename = "Graph 04 churn by contract.png",
  plot = p4,
  path = graph_dir,
  width = 9,
  height = 5,
  dpi = 300
)

#graph 5 Add on Service Vs Churn

p5 <- ggplot(
  telco_clean,
  aes(x = factor(num_addon_services), fill = Churn)
) +
  geom_bar(position = "fill") +
  scale_fill_manual(
    values = c("No" = "#3498DB", "Yes" = "#E74C3C")
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  labs(
    title = "Churn Proportion by Number of Add-on Services",
    x = "Number of Add-on Services",
    y = "Proportion of Customers",
    fill = "Churn Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

print(p5)

ggsave(
  filename = "Graph 05 addon services vs churn.png",
  plot = p5,
  path = graph_dir,
  width = 8,
  height = 5,
  dpi = 300
)


# Step 10  EXPORT CLEANED DATASET

# Set project location
project_dir <- "C:/Users/thara/OneDrive/Attachments/Desktop/Telecom Customer Churn Project"

setwd(project_dir)

# Create data folder if it does not exist
dir.create(
  "data",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save cleaned dataset as CSV
csv_file <- file.path(
  project_dir,
  "data",
  "cleaned telco churn.csv"
)

write.csv(
  telco_clean,
  csv_file,
  row.names = FALSE
)

# Save cleaned dataset as RDS
rds_file <- file.path(
  project_dir,
  "data",
  "cleaned_telco_churn.rds"
)

saveRDS(
  telco_clean,
  rds_file
)

# Final confirmation
cat("\nMEMBER 01 COMPLETED!\n")

cat("\nCSV FILE LOCATION:\n")
cat(normalizePath(csv_file), "\n")

cat("\nRDS FILE LOCATION:\n")
cat(normalizePath(rds_file), "\n")

cat("\nCSV FILE EXISTS:", file.exists(csv_file), "\n")
cat("RDS FILE EXISTS:", file.exists(rds_file), "\n")

# Check final dataset dimensions
cat("\nFINAL DATASET DIMENSIONS:\n")
print(dim(telco_clean))

# Check final dataset structure
cat("\nFINAL DATASET STRUCTURE:\n")
str(telco_clean)

cat("\nMEMBER 01 EXPORT COMPLETED SUCCESSFULLY!\n")

total_missing_after <- sum(
  sapply(telco_clean, function(x) sum(is.na(x)))
)

cat("Total missing values after cleaning:",
    total_missing_after)


















