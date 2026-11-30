source("R/member 02/01_setup.R")

telco <- read.csv(
  dataset_path,
  check.names = FALSE
)

stopifnot(all(telco$Churn %in% c("Yes", "No")))

telco$Churn <- factor(
  telco$Churn,
  levels = c("No", "Yes")
)

theme_set(theme_minimal(base_size = 12))
# Graph 01 - Contract and Tenure Churn Heatmap

heatmap_data <- telco %>%
  group_by(Contract, tenure_group) %>%
  summarise(
    Customers = n(),
    Churned = sum(Churn == "Yes"),
    Churn_Rate = Churned / Customers,
    .groups = "drop"
  )

print(heatmap_data)

graph01 <- ggplot(
  heatmap_data,
  aes(
    x = Contract,
    y = tenure_group,
    fill = Churn_Rate
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = scales::percent(
      Churn_Rate,
      accuracy = 0.1
    )),
    color = "black",
    size = 4
  ) +
  scale_fill_gradient(
    low = "#FFF5F0",
    high = "#EF4444",
    labels = scales::percent
  ) +
  labs(
    title = "Churn Rate by Contract and Tenure",
    subtitle = "Customer churn across contract and tenure groups",
    x = "Contract Type",
    y = "Tenure Group",
    fill = "Churn Rate"
  ) +
  theme_minimal()

print(graph01)

ggsave(
  file.path(graphs_path, "01_contract_tenure_heatmap.png"),
  plot = graph01,
  width = 10,
  height = 6,
  dpi = 300
)

write.csv(
  heatmap_data,
  file.path(results_path, "01_contract_tenure_churn.csv"),
  row.names = FALSE
)


# Graph 02 - Payment Method Churn Rate

payment_data <- telco %>%
  group_by(PaymentMethod) %>%
  summarise(
    Customers = n(),
    Churned = sum(Churn == "Yes"),
    Churn_Rate = Churned / Customers,
    .groups = "drop"
  )

print(payment_data)

graph02 <- ggplot(
  payment_data,
  aes(
    x = reorder(PaymentMethod, Churn_Rate),
    y = Churn_Rate,
    fill = PaymentMethod
  )
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = scales::percent(
      Churn_Rate,
      accuracy = 0.1
    )),
    hjust = -0.1,
    size = 4
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::percent,
    expand = expansion(mult = c(0, 0.2))
  ) +
  scale_fill_manual(
    values = c(
      "#2563EB",
      "#0D9488",
      "#DC2626",
      "#9333EA"
    )
  ) +
  labs(
    title = "Customer Churn Rate by Payment Method",
    subtitle = "Comparison of customer payment behaviour",
    x = "Payment Method",
    y = "Churn Rate"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(graph02)

ggsave(
  file.path(graphs_path, "02_payment_method_churn.png"),
  plot = graph02,
  width = 10,
  height = 6,
  dpi = 300
)

write.csv(
  payment_data,
  file.path(results_path, "02_payment_method_churn.csv"),
  row.names = FALSE
)


# Graph 03 - Internet Service and Technical Support

support_data <- telco %>%
  filter(InternetService != "No") %>%
  group_by(InternetService, TechSupport) %>%
  summarise(
    Customers = n(),
    Churned = sum(Churn == "Yes"),
    Churn_Rate = Churned / Customers,
    .groups = "drop"
  )

print(support_data)

graph03 <- ggplot(
  support_data,
  aes(
    x = InternetService,
    y = Churn_Rate,
    fill = TechSupport
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = scales::percent(
      Churn_Rate,
      accuracy = 0.1
    )),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent,
    expand = expansion(mult = c(0, 0.15))
  ) +
  scale_fill_manual(
    values = c(
      "No" = "#DC2626",
      "Yes" = "#16A34A",
      "No internet service" = "#94A3B8"
    )
  ) +
  labs(
    title = "Internet Service and Technical Support",
    subtitle = "Churn rates among internet subscribers",
    x = "Internet Service",
    y = "Churn Rate",
    fill = "Technical Support"
  ) +
  theme_minimal()

print(graph03)

ggsave(
  file.path(graphs_path, "03_internet_technical_support.png"),
  plot = graph03,
  width = 10,
  height = 6,
  dpi = 300
)

write.csv(
  support_data,
  file.path(results_path, "03_internet_technical_support.csv"),
  row.names = FALSE
)

# Graph 04 - Monthly Charge Band and Contract

charge_data <- telco %>%
  group_by(monthly_charge_band, Contract) %>%
  summarise(
    Customers = n(),
    Churned = sum(Churn == "Yes"),
    Churn_Rate = Churned / Customers,
    .groups = "drop"
  )

print(charge_data)

graph04 <- ggplot(
  charge_data,
  aes(
    x = monthly_charge_band,
    y = Churn_Rate,
    fill = Contract
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = scales::percent(
      Churn_Rate,
      accuracy = 0.1
    )),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_y_continuous(
    labels = scales::percent,
    expand = expansion(mult = c(0, 0.15))
  ) +
  scale_fill_manual(
    values = c(
      "Month-to-month" = "#DC2626",
      "One year" = "#2563EB",
      "Two year" = "#16A34A"
    )
  ) +
  labs(
    title = "Churn Rate by Charge Band and Contract",
    subtitle = "Relationship between pricing and contract duration",
    x = "Monthly Charge Band",
    y = "Churn Rate",
    fill = "Contract Type"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

print(graph04)

ggsave(
  file.path(graphs_path, "04_charge_band_contract.png"),
  plot = graph04,
  width = 12,
  height = 7,
  dpi = 300
)

write.csv(
  charge_data,
  file.path(results_path, "04_charge_band_contract.csv"),
  row.names = FALSE
)
