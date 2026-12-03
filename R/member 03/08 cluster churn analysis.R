source("R/member 03/01_setup.R")

churn_data <- read.csv(
  file.path(
    results_path,
    "16_Customer_Segments.csv"
  )
)

churn_data$Cluster <- factor(churn_data$Cluster)

print(table(churn_data$Churn))

stopifnot(
  !anyNA(churn_data$Churn),
  all(churn_data$Churn %in% c("Yes", "No"))
)


churn_table <- table(
  churn_data$Cluster,
  churn_data$Churn
)

cat("\n===== CUSTOMER CHURN DISTRIBUTION =====\n")
print(churn_table)

cat("\n===== CHURN PERCENTAGE BY CLUSTER =====\n")
print(
  round(
    prop.table(churn_table, margin = 1) * 100,
    2
  )
)


churn_summary <- churn_data %>%
  group_by(Cluster, Segment_Name) %>%
  summarise(
    Total_Customers = n(),
    Churned_Customers = sum(Churn == "Yes"),
    Retained_Customers = sum(Churn == "No"),
    Churn_Rate = round(
      mean(Churn == "Yes") * 100,
      2
    ),
    Retention_Rate = round(
      mean(Churn == "No") * 100,
      2
    ),
    .groups = "drop"
  )

cat("\n===== CLUSTER-WISE CHURN ANALYSIS =====\n")
print(churn_summary, width = Inf)


churn_rate_plot <- ggplot(
  churn_summary,
  aes(
    x = Cluster,
    y = Churn_Rate,
    fill = Cluster
  )
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste0(Churn_Rate, "%")),
    vjust = -0.5,
    size = 6
  ) +
  scale_fill_manual(
    values = c("#2563EB", "#F59E0B")
  ) +
  scale_y_continuous(
    limits = c(0, 100)
  ) +
  labs(
    title = "Customer Churn Rate by Cluster",
    subtitle = "Comparison of Customer Segments",
    x = "Customer Cluster",
    y = "Churn Rate (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    legend.position = "none"
  )

print(churn_rate_plot)

ggsave(
  file.path(
    graphs_path,
    "10_Cluster_Churn_Rate.png"
  ),
  plot = churn_rate_plot,
  width = 10,
  height = 7,
  dpi = 300
)


churn_distribution_plot <- ggplot(
  churn_data,
  aes(
    x = Cluster,
    fill = Churn
  )
) +
  geom_bar(
    position = "fill",
    width = 0.6
  ) +
  scale_fill_manual(
    values = c(
      "No" = "#16A34A",
      "Yes" = "#DC2626"
    )
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  labs(
    title = "Churn and Retention by Cluster",
    subtitle = "Customer Segment Comparison",
    x = "Customer Cluster",
    y = "Customer Percentage",
    fill = "Churn Status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    legend.position = "bottom"
  )

print(churn_distribution_plot)

ggsave(
  file.path(
    graphs_path,
    "11_Cluster_Churn_Distribution.png"
  ),
  plot = churn_distribution_plot,
  width = 10,
  height = 7,
  dpi = 300
)



chi_square_test <- chisq.test(
  churn_table,
  correct = FALSE
)

cat("\n===== CHI-SQUARE TEST =====\n")
print(chi_square_test)

cat("\n===== EXPECTED FREQUENCIES =====\n")
print(chi_square_test$expected)

cat("\n===== STATISTICAL DECISION =====\n")
if (chi_square_test$p.value < 0.05) {
  cat("Reject the null hypothesis.\n")
  cat("A statistically significant association exists.\n")
} else {
  cat("Fail to reject the null hypothesis.\n")
}


cramers_v <- sqrt(
  as.numeric(chi_square_test$statistic) /
    (
      sum(churn_table) *
        min(
          nrow(churn_table) - 1,
          ncol(churn_table) - 1
        )
    )
)

cat("\n===== CRAMER'S V ANALYSIS =====\n")

cat(
  "Cramer's V:",
  round(cramers_v, 4),
  "\n"
)


write.csv(
  churn_summary,
  file.path(
    results_path,
    "17_Cluster_Churn_Summary.csv"
  ),
  row.names = FALSE
)

write.csv(
  as.data.frame.matrix(churn_table),
  file.path(
    results_path,
    "18_Cluster_Churn_Contingency_Table.csv"
  )
)

statistical_results <- data.frame(
  Chi_Square = as.numeric(
    chi_square_test$statistic
  ),
  Degrees_of_Freedom = as.numeric(
    chi_square_test$parameter
  ),
  P_Value = chi_square_test$p.value,
  Cramers_V = cramers_v
)

write.csv(
  statistical_results,
  file.path(
    results_path,
    "19_Statistical_Test_Results.csv"
  ),
  row.names = FALSE
)

cat("\nCluster churn analysis completed successfully.\n")