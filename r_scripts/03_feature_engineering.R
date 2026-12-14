
# M3 - Feature Engineering
# E-Commerce Customer Churn Analysis

# Load cleaned dataset
df <- readRDS("data/processed_data/01_clean_data.rds")


# Feature Engineering

# 1. Age Group
df$Age_Group <- cut(
  df$Age,
  breaks = c(18, 30, 45, 60, Inf),
  labels = c("18-29", "30-44", "45-59", "60+"),
  right = FALSE
)

# 2. Inactivity Level
df$Inactivity_Level <- cut(
  df$Days_Since_Last_Login,
  breaks = c(0, 31, 91, Inf),
  labels = c("Active", "Moderate", "Inactive"),
  right = FALSE
)

# 3. Support Frequency
df$Support_Frequency <- cut(
  df$Customer_Service_Calls,
  breaks = c(0, 1, 3, Inf),
  labels = c("None", "Moderate", "High"),
  right = FALSE
)

# 4. Log Monthly Spend
df$Log_Monthly_Spend <- log1p(df$Monthly_Spend)

# 5. Inactivity Support Interaction
df$Inactivity_Support_Interaction <-
  df$Days_Since_Last_Login * df$Customer_Service_Calls

# 6. Adjusted Spend Per Call
df$Adjusted_Spend_Per_Call <-
  df$Monthly_Spend / (df$Customer_Service_Calls + 1)


# Check engineered dataset
print(dim(df))
print(colSums(is.na(df)))

stopifnot(nrow(df) == 10000)
stopifnot(ncol(df) == 20)
stopifnot(!anyNA(df))

cat("Feature engineering completed successfully.\n")


# Remove customer identification from predictors
features_data <- df
features_data$Customer_ID <- NULL


# Stratified 80/20 train-test split
set.seed(2026)

train_index <- unlist(lapply(
  split(seq_len(nrow(features_data)), features_data$Churn),
  function(x) sample(x, size = round(length(x) * 0.8))
))

test_index <- setdiff(
  seq_len(nrow(features_data)),
  train_index
)

train_data <- features_data[train_index, ]
test_data <- features_data[test_index, ]

# Check dataset sizes
stopifnot(nrow(train_data) == 8000)
stopifnot(nrow(test_data) == 2000)

cat("Training rows:", nrow(train_data), "\n")
cat("Testing rows:", nrow(test_data), "\n")

# Check churn distribution
print(table(train_data$Churn))
print(table(test_data$Churn))


# Data Scaling

# Select numerical predictors
numeric_cols <- names(train_data)[
  sapply(train_data, is.numeric)
]

numeric_cols <- setdiff(numeric_cols, "Churn")

# Calculate mean and standard deviation from training data
train_mean <- sapply(train_data[numeric_cols], mean)
train_sd <- sapply(train_data[numeric_cols], sd)

# Prevent division by zero
train_sd[train_sd == 0] <- 1

# Keep original datasets unchanged
train_scaled <- train_data
test_scaled <- test_data

# Scale training dataset
train_scaled[numeric_cols] <- scale(
  train_data[numeric_cols],
  center = train_mean,
  scale = train_sd
)

# Scale testing dataset using training parameters
test_scaled[numeric_cols] <- scale(
  test_data[numeric_cols],
  center = train_mean,
  scale = train_sd
)

cat("Data scaling completed successfully.\n")


# Feature Dictionary

feature_dictionary <- data.frame(
  Feature = c(
    "Age_Group",
    "Inactivity_Level",
    "Support_Frequency",
    "Log_Monthly_Spend",
    "Inactivity_Support_Interaction",
    "Adjusted_Spend_Per_Call"
  ),
  
  Description = c(
    "Customer age categories",
    "Customer inactivity categories",
    "Customer support usage categories",
    "Log transformation of monthly spending",
    "Interaction between inactivity and support calls",
    "Monthly spending adjusted by support calls"
  ),
  
  Calculation = c(
    "18-29, 30-44, 45-59, 60+ years",
    "0-30, 31-90, 91+ days",
    "0, 1-2, 3+ calls",
    "log(1 + Monthly_Spend)",
    "Days_Since_Last_Login * Customer_Service_Calls",
    "Monthly_Spend / (Customer_Service_Calls + 1)"
  ),
  
  Purpose = c(
    "Identify age-based customer segments",
    "Identify differences in customer engagement",
    "Identify patterns in support usage",
    "Reduce the influence of high spending values",
    "Capture combined inactivity and support behaviour",
    "Compare spending relative to support usage"
  ),
  
  Type = c(
    "Categorical",
    "Categorical",
    "Categorical",
    "Numeric",
    "Numeric",
    "Numeric"
  )
)


# Final Validation

# Check dataset dimensions
stopifnot(nrow(features_data) == 10000)
stopifnot(ncol(features_data) == 19)
stopifnot(nrow(train_data) == 8000)
stopifnot(nrow(test_data) == 2000)

# Check missing values
stopifnot(!anyNA(train_scaled))
stopifnot(!anyNA(test_scaled))

# Confirm Customer_ID is excluded
stopifnot(!"Customer_ID" %in% names(train_data))
stopifnot(!"Customer_ID" %in% names(test_data))

# Check unique customers and train-test separation
stopifnot(!anyDuplicated(df$Customer_ID))

stopifnot(length(intersect(
  df$Customer_ID[train_index],
  df$Customer_ID[test_index]
)) == 0)

# Check for infinite numerical values
stopifnot(all(is.finite(
  as.matrix(train_scaled[numeric_cols])
)))

stopifnot(all(is.finite(
  as.matrix(test_scaled[numeric_cols])
)))

# Confirm target variable remains unchanged
stopifnot(identical(train_data$Churn, train_scaled$Churn))
stopifnot(identical(test_data$Churn, test_scaled$Churn))

cat("All validation checks passed.\n")


# Save processed datasets

saveRDS(
  features_data,
  "data/processed_data/features_data.rds"
)

saveRDS(
  train_data,
  "data/processed_data/train.rds"
)

saveRDS(
  test_data,
  "data/processed_data/test.rds"
)

saveRDS(
  train_scaled,
  "data/processed_data/train_scaled.rds"
)

saveRDS(
  test_scaled,
  "data/processed_data/test_scaled.rds"
)

# Save customer IDs for KNN risk identification

test_customer_ids <- df$Customer_ID[test_index]

# Validate customer IDs
stopifnot(
  length(test_customer_ids) == nrow(test_data),
  !anyNA(test_customer_ids),
  !anyDuplicated(test_customer_ids)
)

# Save customer ID mapping
saveRDS(
  test_customer_ids,
  "data/processed_data/test_customer_ids.rds"
)

cat("Test customer IDs saved successfully.\n")

cat("Datasets saved successfully.\n")


# Save feature dictionary
write.csv(
  feature_dictionary,
  "outputs/tables/feature_dictionary.csv",
  row.names = FALSE
)

cat("Feature dictionary saved successfully.\n")
cat("M3 feature engineering completed successfully.\n")
