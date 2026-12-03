source("R/member 03/01_setup.R")

churn_data <- read.csv(
  file.path(
    results_path,
    "09_Clustered_Customer_Data.csv"
  )
)

final_model <- readRDS(
  file.path(
    results_path,
    "final_kmeans_model.rds"
  )
)

churn_data$Cluster <- factor(churn_data$Cluster)


cluster_profile <- churn_data %>%
  group_by(Cluster) %>%
  summarise(
    Customers = n(),
    Average_Tenure = mean(tenure),
    Average_Monthly_Charges = mean(MonthlyCharges),
    Average_Total_Charges = mean(TotalCharges),
    Average_Addon_Services = mean(num_addon_services),
    .groups = "drop"
  ) %>%
  mutate(
    across(where(is.numeric), ~ round(.x, 2))
  )

cat("\n===== CUSTOMER CLUSTER PROFILES =====\n")
print(cluster_profile, width = Inf)


profile_heatmap_data <- as.data.frame(
  final_model$centers
)

profile_heatmap_data$Cluster <- factor(
  rownames(profile_heatmap_data)
)

profile_heatmap_data <- profile_heatmap_data %>%
  pivot_longer(
    cols = -Cluster,
    names_to = "Variable",
    values_to = "Standardized_Mean"
  )

profile_heatmap <- ggplot(
  profile_heatmap_data,
  aes(
    x = Variable,
    y = Cluster,
    fill = Standardized_Mean
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = round(Standardized_Mean, 2)),
    size = 6
  ) +
  scale_fill_gradient2(
    low = "#2563EB",
    mid = "white",
    high = "#DC2626",
    midpoint = 0
  ) +
  labs(
    title = "Customer Cluster Profile Heatmap",
    subtitle = "Standardized Customer Characteristics",
    x = "Customer Characteristics",
    y = "Cluster",
    fill = "Z-score"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )

print(profile_heatmap)

ggsave(
  file.path(
    graphs_path,
    "08_Cluster_Profile_Heatmap.png"
  ),
  plot = profile_heatmap,
  width = 10,
  height = 6,
  dpi = 300
)


profile_long <- churn_data %>%
  select(
    Cluster,
    tenure,
    MonthlyCharges,
    num_addon_services
  ) %>%
  pivot_longer(
    cols = -Cluster,
    names_to = "Variable",
    values_to = "Value"
  )

characteristics_plot <- ggplot(
  profile_long,
  aes(
    x = Cluster,
    y = Value,
    fill = Cluster
  )
) +
  geom_boxplot(alpha = 0.8) +
  facet_wrap(
    ~ Variable,
    scales = "free_y",
    nrow = 1
  ) +
  scale_fill_manual(
    values = c("#2563EB", "#F59E0B")
  ) +
  labs(
    title = "Customer Characteristics by Cluster",
    subtitle = "Comparison of Customer Segments",
    x = "Customer Cluster",
    y = "Value"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16
    ),
    legend.position = "none"
  )

print(characteristics_plot)

ggsave(
  file.path(
    graphs_path,
    "09_Customer_Characteristics.png"
  ),
  plot = characteristics_plot,
  width = 13,
  height = 6,
  dpi = 300
)


write.csv(
  cluster_profile,
  file.path(
    results_path,
    "13_Customer_Cluster_Profiles.csv"
  ),
  row.names = FALSE
)

write.csv(
  profile_heatmap_data,
  file.path(
    results_path,
    "14_Standardized_Cluster_Profiles.csv"
  ),
  row.names = FALSE
)

cat("\nCluster profiling completed successfully.\n")



segment_names <- c(
  "1" = "Low-Spending, Shorter-Tenure Customers",
  "2" = "High-Spending, Long-Tenure Customers"
)

cluster_profile$Segment_Name <- unname(
  segment_names[as.character(cluster_profile$Cluster)]
)

churn_data$Segment_Name <- unname(
  segment_names[as.character(churn_data$Cluster)]
)

cat("\n===== FINAL CUSTOMER SEGMENTS =====\n")
print(cluster_profile, width = Inf)



write.csv(
  cluster_profile,
  file.path(
    results_path,
    "15_Final_Customer_Segment_Profiles.csv"
  ),
  row.names = FALSE
)

write.csv(
  churn_data,
  file.path(
    results_path,
    "16_Customer_Segments.csv"
  ),
  row.names = FALSE
)

cat("\nCustomer segment identification completed.\n")
