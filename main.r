# Install required packages 
install.packages(c("tidyverse", "lubridate", "janitor", "gridExtra", "scales"))
library(tidyverse)
library(lubridate)
library(janitor)
library(gridExtra)
library(scales)

# Optional packages (install if available, otherwise use alternatives)
# install.packages(c("VIM", "car", "effsize", "moments"))
suppressPackageStartupMessages({
  if(requireNamespace("VIM", quietly = TRUE)) {
    library(VIM)
    vim_available <- TRUE
  } else {
    vim_available <- FALSE
    cat("VIM package not available - using alternative missing data visualization\n")
  }
  
  if(requireNamespace("car", quietly = TRUE)) {
    library(car)
    car_available <- TRUE
  } else {
    car_available <- FALSE
    cat("car package not available - using alternative variance tests\n")
  }
  
  if(requireNamespace("effsize", quietly = TRUE)) {
    library(effsize)
    effsize_available <- TRUE
  } else {
    effsize_available <- FALSE
    cat("effsize package not available - will calculate Cohen's d manually\n")
  }
  
  if(requireNamespace("moments", quietly = TRUE)) {
    library(moments)
    moments_available <- TRUE
  } else {
    moments_available <- FALSE
    cat("moments package not available - will calculate skewness manually\n")
  }
})

# Set working directory (adjust as needed)
# setwd("~/Desktop")
# DATA LOADING & INITIAL EXPLORATION


cat("Loading Online Retail II Dataset...\n")
data_raw <- read_csv("online_retail_II.csv", show_col_types = FALSE) %>% 
  clean_names()


cat("Dataset Dimensions:", nrow(data_raw), "rows,", ncol(data_raw), "columns\n")
glimpse(data_raw)

cat("\nColumn names after cleaning:\n")
print(colnames(data_raw))

cat("\nMissing Values Summary:\n")
missing_summary <- data_raw %>%
  summarise_all(~sum(is.na(.))) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Missing_Count") %>%
  mutate(Missing_Percentage = round(Missing_Count / nrow(data_raw) * 100, 2)) %>%
  arrange(desc(Missing_Count))

print(missing_summary)

# Visualize missing data patterns
if(vim_available) {
  VIM::aggr(data_raw, col = c('navyblue', 'red'), numbers = TRUE, sortVars = TRUE)
} else {
  # Alternative missing data visualization
  missing_plot_data <- data_raw %>%
    summarise_all(~sum(is.na(.))) %>%
    pivot_longer(everything(), names_to = "Variable", values_to = "Missing_Count") %>%
    mutate(Missing_Percentage = Missing_Count / nrow(data_raw) * 100)
  
  ggplot(missing_plot_data, aes(x = reorder(Variable, Missing_Count), y = Missing_Percentage)) +
    geom_col(fill = "red", alpha = 0.7) +
    coord_flip() +
    labs(title = "Missing Data Percentage by Variable", 
         x = "Variables", y = "Missing Percentage") +
    theme_minimal()
}

# DATA CLEANING & PREPROCESSING
cat("\nStarting Data Cleaning Process...\n")

# Step 1: Handle missing values and data quality issues
data_clean <- data_raw %>%
  filter(!is.na(customer_id), 
         !is.na(invoice),
         !is.na(invoice_date)) %>%
  mutate(description = ifelse(is.na(description), "UNKNOWN_PRODUCT", description)) %>%
  
  # Clean and validate numeric fields
  filter(!is.na(quantity), !is.na(price)) %>%
  filter(quantity > 0, price > 0) %>%  # Remove negative quantities and price
  
  # Parse and clean date column
  mutate(
    invoice_date_parsed = case_when(
      str_detect(invoice_date, "/") ~ dmy_hm(invoice_date),
      str_detect(invoice_date, "-") ~ ymd_hms(invoice_date),
      TRUE ~ dmy_hm(invoice_date)
    )
  ) %>%
  filter(!is.na(invoice_date_parsed)) %>%
  
  # Create derived variables
  mutate(
    invoice_date_only = as.Date(invoice_date_parsed),
    year = year(invoice_date_parsed),
    month = month(invoice_date_parsed, label = TRUE),
    weekday = wday(invoice_date_parsed, label = TRUE),
    hour = hour(invoice_date_parsed),
    revenue = quantity * price,
    log_revenue = log1p(revenue),
    
    # Create weekend indicator
    is_weekend = weekday %in% c("Sat", "Sun"),
    day_type = ifelse(is_weekend, "Weekend", "Weekday"),
    
    # Create product categories (simplified)
    product_category = case_when(
      str_detect(str_to_upper(description), "CHRISTMAS|XMAS") ~ "Christmas",
      str_detect(str_to_upper(description), "CANDLE|LIGHT") ~ "Candles & Lighting",
      str_detect(str_to_upper(description), "BAG|LUNCH|SHOPPING") ~ "Bags",
      str_detect(str_to_upper(description), "DECORATION|ORNAMENT") ~ "Decorations",
      str_detect(str_to_upper(description), "GIFT|PRESENT") ~ "Gifts",
      TRUE ~ "Other"
    )
  ) %>%
  
  # Remove extreme outliers
  filter(revenue <= quantile(revenue, 0.99, na.rm = TRUE))

# Create customer level aggregations
customer_summary <- data_clean %>%
  group_by(customer_id) %>%
  summarise(
    total_orders = n_distinct(invoice),
    total_transactions = n(),
    total_spent = sum(revenue),
    avg_order_value = mean(revenue),
    median_order_value = median(revenue),
    first_purchase = min(invoice_date_only),
    last_purchase = max(invoice_date_only),
    customer_lifespan = as.numeric(last_purchase - first_purchase),
    unique_products = n_distinct(stock_code),
    favorite_category = names(sort(table(product_category), decreasing = TRUE))[1],
    .groups = 'drop'
  ) %>%
  mutate(
    customer_type = case_when(
      total_orders == 1 ~ "One-Time",
      total_orders <= 3 ~ "Occasional",
      total_orders <= 10 ~ "Regular",
      TRUE ~ "VIP"
    ),
    customer_value_segment = case_when(
      total_spent <= quantile(total_spent, 0.33) ~ "Low Value",
      total_spent <= quantile(total_spent, 0.67) ~ "Medium Value",
      TRUE ~ "High Value"
    )
  )

# Merge customer data back with transaction data
data_analysis <- data_clean %>%
  left_join(customer_summary, by = "customer_id")

cat("Data cleaning completed!\n")
cat("Clean dataset:", nrow(data_analysis), "rows,", ncol(data_analysis), "columns\n")
cat("Unique customers:", n_distinct(data_analysis$customer_id), "\n")
cat("Date range:", min(data_analysis$invoice_date_only), "to", max(data_analysis$invoice_date_only), "\n")

# EXPLORATORY DATA ANALYSIS & DESCRIPTIVE STATISTICS

cat("\nDESCRIPTIVE STATISTICS\n")

# Overall revenue statistics
revenue_stats <- data_analysis %>%
  summarise(
    count = n(),
    mean_revenue = mean(revenue),
    median_revenue = median(revenue),
    sd_revenue = sd(revenue),
    min_revenue = min(revenue),
    max_revenue = max(revenue),
    q25 = quantile(revenue, 0.25),
    q75 = quantile(revenue, 0.75),
    skewness = if(moments_available) moments::skewness(revenue) else {
      n <- length(revenue)
      m3 <- sum((revenue - mean(revenue))^3) / n
      s3 <- (sum((revenue - mean(revenue))^2) / n)^(3/2)
      m3 / s3
    }
  )

print("Overall Revenue Statistics:")
print(revenue_stats)

# Customer type analysis
customer_type_stats <- data_analysis %>%
  group_by(customer_type) %>%
  summarise(
    count = n(),
    unique_customers = n_distinct(customer_id),
    mean_revenue = mean(revenue),
    median_revenue = median(revenue),
    sd_revenue = sd(revenue),
    total_revenue = sum(revenue),
    avg_order_value = mean(avg_order_value),
    .groups = 'drop'
  )

print("\nCustomer Type Statistics:")
print(customer_type_stats)

# Product category analysis
category_stats <- data_analysis %>%
  group_by(product_category) %>%
  summarise(
    count = n(),
    mean_revenue = mean(revenue),
    median_revenue = median(revenue),
    total_revenue = sum(revenue),
    unique_products = n_distinct(stock_code),
    .groups = 'drop'
  ) %>%
  arrange(desc(total_revenue))

print("\nProduct Category Statistics:")
print(category_stats)

# Temporal analysis
temporal_stats <- data_analysis %>%
  group_by(day_type) %>%
  summarise(
    count = n(),
    mean_revenue = mean(revenue),
    median_revenue = median(revenue),
    total_revenue = sum(revenue),
    .groups = 'drop'
  )

print("\nTemporal (Weekday vs Weekend) Statistics:")
print(temporal_stats)

# 5. DATA VISUALIZATION

# Revenue distribution
p1 <- ggplot(data_analysis, aes(x = revenue)) +
  geom_histogram(bins = 50, fill = "steelblue", alpha = 0.7) +
  scale_x_log10(labels = scales::dollar_format()) +
  labs(title = "Revenue Distribution (Log Scale)", x = "Revenue", y = "Frequency") +
  theme_minimal()

# Revenue by customer type
p2 <- ggplot(data_analysis, aes(x = customer_type, y = revenue, fill = customer_type)) +
  geom_boxplot() +
  scale_y_log10(labels = scales::dollar_format()) +
  labs(title = "Revenue by Customer Type", x = "Customer Type", y = "Revenue (Log Scale)") +
  theme_minimal() +
  theme(legend.position = "none")

# Revenue by product category
p3 <- ggplot(category_stats, aes(x = reorder(product_category, total_revenue), y = total_revenue)) +
  geom_col(fill = "darkgreen", alpha = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(title = "Total Revenue by Product Category", x = "Category", y = "Total Revenue") +
  theme_minimal()

# Temporal patterns
p4 <- ggplot(data_analysis, aes(x = day_type, y = revenue, fill = day_type)) +
  geom_boxplot() +
  scale_y_log10(labels = scales::dollar_format()) +
  labs(title = "Revenue: Weekday vs Weekend", x = "Day Type", y = "Revenue (Log Scale)") +
  theme_minimal() +
  theme(legend.position = "none")

# Display plots
grid.arrange(p1, p2, p3, p4, ncol = 2, nrow = 2)


# STATISTICAL HYPOTHESES TESTING


cat("\n INFERENTIAL STATISTICS \n")

# HYPOTHESIS 1: Repeat customers vs One-time customers
cat("HYPOTHESIS 1: Testing difference between customer types\n")
cat("H0: No difference in average revenue between customer types\n")
cat("H1: Significant difference exists\n\n")

# Check assumptions for t-test
# Normality check (using log-transformed data due to skewness)
shapiro_test_sample <- data_analysis %>%
  sample_n(min(5000, nrow(data_analysis))) %>%  # Sample for computational efficiency
  select(customer_type, log_revenue)

# Testing variance unequality
if(car_available) {
  levene_test1 <- car::leveneTest(log_revenue ~ customer_type, data = data_analysis)
  cat("Levene's Test for unquality of Variances (Customer Type):\n")
  print(levene_test1)
} else {
  bartlett_test1 <- bartlett.test(log_revenue ~ customer_type, data = data_analysis)
  cat("Bartlett Test for Homogeneity of Variances (Customer Type):\n")
  print(bartlett_test1)
}

# Perform Welch's t-test
# Compare One-Time vs others
onetime_vs_repeat <- data_analysis %>%
  mutate(customer_group = ifelse(customer_type == "One-Time", "One-Time", "Repeat"))

t_test1 <- t.test(log_revenue ~ customer_group, data = onetime_vs_repeat, var.equal = FALSE)
cat("\nWelch's t-test: One-Time vs Repeat Customers\n")
print(t_test1)

# Effect size (Cohen's d)
if(effsize_available) {
  cohens_d1 <- effsize::cohen.d(log_revenue ~ customer_group, data = onetime_vs_repeat)
  cat("\nEffect Size (Cohen's d):\n")
  print(cohens_d1)
} else {
  # Manual Cohen's d calculation
  group_stats <- onetime_vs_repeat %>%
    group_by(customer_group) %>%
    summarise(
      mean_val = mean(log_revenue),
      sd_val = sd(log_revenue),
      n_val = n(),
      .groups = 'drop'
    )
  
  # Pooled standard deviation
  pooled_sd <- sqrt(((group_stats$n_val[1] - 1) * group_stats$sd_val[1]^2 + 
                       (group_stats$n_val[2] - 1) * group_stats$sd_val[2]^2) / 
                      (group_stats$n_val[1] + group_stats$n_val[2] - 2))
  
  cohens_d_manual <- abs(group_stats$mean_val[1] - group_stats$mean_val[2]) / pooled_sd
  cat("\nEffect Size (Cohen's d):", round(cohens_d_manual, 4), "\n")
  
  # Interpretation
  if(cohens_d_manual < 0.2) {
    interpretation <- "negligible"
  } else if(cohens_d_manual < 0.5) {
    interpretation <- "small"
  } else if(cohens_d_manual < 0.8) {
    interpretation <- "medium"
  } else {
    interpretation <- "large"
  }
  cat("Effect size interpretation:", interpretation, "\n")
}

# HYPOTHESIS 2: Product category differences
cat("\n\nHYPOTHESIS 2: Testing differences across product categories\n")
cat("H0: No difference in average revenue across categories\n")
cat("H1: Significant difference exists\n\n")

# Check assumptions for ANOVA
# Homogeneity of variances
if(car_available) {
  levene_test2 <- car::leveneTest(log_revenue ~ product_category, data = data_analysis)
  cat("Levene's Test for Homogeneity of Variances (Product Category):\n")
  print(levene_test2)
} else {
  bartlett_test2 <- bartlett.test(log_revenue ~ product_category, data = data_analysis)
  cat("Bartlett Test for Homogeneity of Variances (Product Category):\n")
  print(bartlett_test2)
}

# Perform one-way ANOVA
anova_model <- aov(log_revenue ~ product_category, data = data_analysis)
anova_summary <- summary(anova_model)
cat("\nOne-way ANOVA: Revenue by Product Category\n")
print(anova_summary)

# Post-hoc analysis (Tukey HSD)
if (anova_summary[[1]][["Pr(>F)"]][1] < 0.05) {
  tukey_results <- TukeyHSD(anova_model)
  cat("\nTukey HSD Post-hoc Analysis:\n")
  print(tukey_results)
}

# Effect size (Eta squared)
eta_squared <- anova_summary[[1]][["Sum Sq"]][1] / (anova_summary[[1]][["Sum Sq"]][1] + anova_summary[[1]][["Sum Sq"]][2])
cat("\nEffect Size (Eta squared):", round(eta_squared, 4), "\n")

# HYPOTHESIS 3: Weekday vs Weekend
cat("\n\nHYPOTHESIS 3: Testing weekday vs weekend differences\n")
cat("H0: No difference in average revenue between weekdays and weekends\n")
cat("H1: Significant difference exists\n\n")

# Check assumptions
if(car_available) {
  levene_test3 <- car::leveneTest(log_revenue ~ day_type, data = data_analysis)
  cat("Levene's Test for Homogeneity of Variances (Day Type):\n")
  print(levene_test3)
} else {
  bartlett_test3 <- bartlett.test(log_revenue ~ day_type, data = data_analysis)
  cat("Bartlett Test for Homogeneity of Variances (Day Type):\n")
  print(bartlett_test3)
}

# Perform t-test
t_test3 <- t.test(log_revenue ~ day_type, data = data_analysis, var.equal = FALSE)
cat("\nWelch's t-test: Weekday vs Weekend\n")
print(t_test3)

# Effect size
if(effsize_available) {
  cohens_d3 <- effsize::cohen.d(log_revenue ~ day_type, data = data_analysis)
  cat("\nEffect Size (Cohen's d):\n")
  print(cohens_d3)
} else {
  day_stats <- data_analysis %>%
    group_by(day_type) %>%
    summarise(
      mean_val = mean(log_revenue),
      sd_val = sd(log_revenue),
      n_val = n(),
      .groups = 'drop'
    )
  
  pooled_sd3 <- sqrt(((day_stats$n_val[1] - 1) * day_stats$sd_val[1]^2 + 
                        (day_stats$n_val[2] - 1) * day_stats$sd_val[2]^2) / 
                       (day_stats$n_val[1] + day_stats$n_val[2] - 2))
  
  cohens_d3_manual <- abs(day_stats$mean_val[1] - day_stats$mean_val[2]) / pooled_sd3
  cat("\nEffect Size (Cohen's d):", round(cohens_d3_manual, 4), "\n")
}

# HYPOTHESIS 4: Temporal trend analysis
cat("\n\nHYPOTHESIS 4: Testing for temporal trends\n")
cat("H0: No significant trend in revenue over time\n")
cat("H1: Significant trend exists\n\n")

# Create monthly aggregation for trend analysis
monthly_revenue <- data_analysis %>%
  mutate(month_num = month(invoice_date_parsed)) %>%  # Add numeric month
  group_by(year, month_num) %>%
  summarise(
    total_revenue = sum(revenue),
    avg_revenue = mean(revenue),
    transaction_count = n(),
    month_name = first(month),
    .groups = 'drop'
  ) %>%
  mutate(
    date = as.Date(paste(year, month_num, "01", sep = "-")),
    time_period = as.numeric(date - min(date))
  )

# Linear regression for trend
trend_model <- lm(total_revenue ~ time_period, data = monthly_revenue)
trend_summary <- summary(trend_model)
cat("Linear Trend Analysis (Monthly Revenue):\n")
print(trend_summary)


# MODEL DIAGNOSTICS & ASSUMPTIONS

cat("\n=== MODEL DIAGNOSTICS ===\n")

# Check residuals for trend model
par(mfrow = c(2, 2))
plot(trend_model)
par(mfrow = c(1, 1))

# Durbin-Watson test for autocorrelation
if(car_available) {
  dw_test <- car::durbinWatsonTest(trend_model)
  cat("Durbin-Watson Test for Autocorrelation:\n")
  print(dw_test)
} else {
  residuals <- residuals(trend_model)
  n <- length(residuals)
  dw_stat <- sum(diff(residuals)^2) / sum(residuals^2)
  cat("Durbin-Watson Statistic:", round(dw_stat, 4), "\n")
  cat("Note: Values around 2 indicate no autocorrelation\n")
}


# 8. RESULTS SUMMARY & BUSINESS INSIGHTS


cat("\n=== STATISTICAL RESULTS SUMMARY ===\n")

# Create results summary
results_summary <- data.frame(
  Hypothesis = c("H1: Customer Type Difference", 
                 "H2: Product Category Difference",
                 "H3: Weekday vs Weekend",
                 "H4: Temporal Trend"),
  Test_Used = c("Welch's t-test", "One-way ANOVA", "Welch's t-test", "Linear Regression"),
  P_Value = c(
    round(t_test1$p.value, 4),
    round(anova_summary[[1]][["Pr(>F)"]][1], 4),
    round(t_test3$p.value, 4),
    round(trend_summary$coefficients[2, 4], 4)
  ),
  Significant = c(
    t_test1$p.value < 0.05,
    anova_summary[[1]][["Pr(>F)"]][1] < 0.05,
    t_test3$p.value < 0.05,
    trend_summary$coefficients[2, 4] < 0.05
  ),
  Effect_Size = c(
    if(effsize_available) paste("Cohen's d =", round(cohens_d1$estimate, 3)) else paste("Cohen's d =", round(cohens_d_manual, 3)),
    paste("Eta² =", round(eta_squared, 3)),
    if(effsize_available) paste("Cohen's d =", round(cohens_d3$estimate, 3)) else paste("Cohen's d =", round(cohens_d3_manual, 3)),
    paste("R² =", round(trend_summary$r.squared, 3))
  )
)

print(results_summary)



# ADDITIONAL INSIGHTS FOR BUSINESS RECOMMENDATIONS


# Customer Value Analysis
customer_insights <- customer_summary %>%
  group_by(customer_type) %>%
  summarise(
    count = n(),
    avg_total_spent = mean(total_spent),
    avg_orders = mean(total_orders),
    avg_lifespan = mean(customer_lifespan, na.rm = TRUE),
    retention_potential = mean(total_orders > 1),
    .groups = 'drop'
  )

cat("\nCustomer Value Insights:\n")
print(customer_insights)

# Revenue concentration analysis
revenue_concentration <- data_analysis %>%
  arrange(desc(total_spent)) %>%
  mutate(
    customer_rank = row_number(),
    cumulative_revenue = cumsum(revenue),
    revenue_percentage = cumulative_revenue / sum(revenue) * 100
  )

# Find Pareto principle (80/20 rule)
pareto_point <- revenue_concentration %>%
  filter(revenue_percentage >= 80) %>%
  slice(1) %>%
  pull(customer_rank)

cat("\nPareto Analysis (80/20 Rule):\n")
cat("Top", pareto_point, "transactions generate 80% of revenue\n")
cat("This represents", round(pareto_point / nrow(revenue_concentration) * 100, 1), "% of all transactions\n")

cat("\n=== END OF ANALYSIS ===\n")