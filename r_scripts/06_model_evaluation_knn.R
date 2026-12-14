# Member 5 - KNN Model Evaluation

library(class)
library(pROC)
library(ggplot2)

set.seed(2026)


# Load the saved KNN model

knn_model <- readRDS("outputs/models/knn_models.rds")

test_set <- readRDS("data/processed_data/test.rds")

#Get saved model information

train_x <- knn_model$train_x
train_y <- knn_model$train_y

best_k <- knn_model$best_k

positive <- knn_model$positive
negative <- knn_model$negative

encode_data <- knn_model$encode_data
prepare_data <- knn_model$prepare_data
churn_probability <- knn_model$churn_probability

test_x <- subset(test_set, select = -Churn)

test_y <- factor(
  test_set$Churn,
  levels = levels(train_y)
)


#Feature encoding and scaling

prepared <- prepare_data(train_x, test_x)

train_scale <- prepared$train
test_scale <- prepared$test

head(train_scale)
head(test_scale)


#Apply the final KNN model

classifier_knn <- knn(
  train = train_scale,
  test = test_scale,
  cl = train_y,
  k = best_k,
  prob = TRUE
)

probability <- churn_probability(
  classifier_knn
)

head(classifier_knn)
head(probability)


#Confusion matrix

cm <- table(Actual = test_y,Predicted = classifier_knn)

print(cm)

# Calculate accuracy

misClassError <- mean(
  classifier_knn != test_y
)

accuracy <- 1 - misClassError

print(paste("Accuracy =", accuracy))

# Calculate TP, TN, FP and FN
TP <- cm[positive, positive]
TN <- cm[negative, negative]
FP <- cm[negative, positive]
FN <- cm[positive, negative]

print(paste("True Positive =", TP))
print(paste("True Negative =", TN))
print(paste("False Positive =", FP))
print(paste("False Negative =", FN))


# Calculate precision

precision <- if (TP + FP == 0) {
  0
} else {
  TP / (TP + FP)
}

print(paste("Precision =", precision))


# Calculate recall

recall <- if (TP + FN == 0) {
  0
} else {
  TP / (TP + FN)
}

print(paste("Recall =", recall))


#Calculate F1-score

f1 <- if (precision + recall == 0) {
  0
} else {
  2 * precision * recall /
    (precision + recall)
}

print(paste("F1 Score =", f1))


# Calculate ROC-AUC

roc_result <- roc(
  test_y,
  probability,
  levels = c(negative, positive),
  direction = "<",
  quiet = TRUE
)

auc_value <- as.numeric(auc(roc_result))

print(paste("ROC-AUC =", auc_value))


# Calculate majority-class baseline

majority_class <- names(which.max(table(train_y)))

baseline_accuracy <- mean(test_y == majority_class)

baseline_precision <- if (
  majority_class == positive
) {
  mean(test_y == positive)
} else {
  0
}

baseline_recall <- if (
  majority_class == positive
) {
  1
} else {
  0
}

baseline_f1 <- if (
  baseline_precision + baseline_recall == 0
) {
  0
} else {
  2 * baseline_precision * baseline_recall /
    (baseline_precision + baseline_recall)
}

print(paste(
  "Baseline Accuracy =", baseline_accuracy
))


# Create model comparison table

comparison <- data.frame(
  Model = c("Majority Baseline", "KNN"),
  Accuracy = c(baseline_accuracy, accuracy),
  Precision = c(baseline_precision, precision),
  Recall = c(baseline_recall, recall),
  F1 = c(baseline_f1, f1),
  AUC = c(0.5, auc_value)
)

print(comparison)

write.csv(
  comparison,
  "outputs/tables/knn_model_comparison.csv",
  row.names = FALSE
)


# Confusion matrix heatmap

cm_data <- as.data.frame(cm)

cm_plot <- ggplot(
  cm_data,
  aes(x = Predicted, y = Actual, fill = Freq)
) +
  geom_tile(color = "white") +
  geom_text(aes(label = Freq), size = 5) +
  scale_fill_gradient(
    low = "lightblue",
    high = "steelblue"
  ) +
  scale_y_discrete(
    limits = rev(levels(test_y))
  ) +
  labs(
    title = "KNN Confusion Matrix",
    x = "Predicted Class",
    y = "Actual Class",
    fill = "Count"
  ) +
  theme_minimal()

print(cm_plot)

ggsave(
  "outputs/figures/knn_confusion_matrix.png",
  plot = cm_plot,
  width = 7,
  height = 5,
  dpi = 300
)


# ROC curve using ggplot2

roc_plot <- ggroc(
  roc_result,
  colour = "blue",
  linewidth = 1.2,
  legacy.axes = TRUE
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "purple"
  ) +
  labs(
    title = "KNN ROC Curve",
    subtitle = paste(
      "AUC =", round(auc_value, 3)
    ),
    x = "False Positive Rate",
    y = "True Positive Rate"
  ) +
  theme_minimal()

print(roc_plot)

ggsave(
  "outputs/figures/knn_roc.png",
  plot = roc_plot,
  width = 7,
  height = 5,
  dpi = 300
)


# Baseline comparison graph

comparison_plot <- ggplot(
  comparison,
  aes(x = Model, y = Accuracy, fill = Model)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste0(
      round(Accuracy * 100, 2), "%"
    )),
    vjust = -0.5
  ) +
  scale_fill_manual(
    values = c(
      "Majority Baseline" = "steelblue",
      "KNN" = "blue"
    )
  ) +
  ylim(0, 1.1) +
  labs(
    title = "Baseline vs KNN Accuracy",
    x = "Model",
    y = "Accuracy"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(comparison_plot)

ggsave(
  "outputs/figures/knn_comparison.png",
  plot = comparison_plot,
  width = 7,
  height = 5,
  dpi = 300
)


# Cost-threshold analysis

cost_FN <- 5000
cost_FP <- 500

thresholds <- seq(0, 1, by = 0.05)

threshold_results <- data.frame(
  Threshold = thresholds,
  False_Negatives = 0,
  False_Positives = 0,
  Total_Cost = 0
)

# Use cross-validation probabilities
cv_probability <- knn_model$cv_probability

for (i in seq_along(thresholds)) {
  
  prediction <- ifelse(
    cv_probability >= thresholds[i],
    positive,
    negative
  )
  
  FN_count <- sum(
    prediction == negative &
      train_y == positive
  )
  
  FP_count <- sum(
    prediction == positive &
      train_y == negative
  )
  
  total_cost <- FN_count * cost_FN +
    FP_count * cost_FP
  
  threshold_results$False_Negatives[i] <-
    FN_count
  
  threshold_results$False_Positives[i] <-
    FP_count
  
  threshold_results$Total_Cost[i] <-
    total_cost
}


#Select the best threshold

best_threshold <- threshold_results$Threshold[
  which.min(threshold_results$Total_Cost)
]

print(paste(
  "Best Threshold =", best_threshold
))

print(threshold_results)

write.csv(
  threshold_results,
  "outputs/tables/knn_threshold_cost.csv",
  row.names = FALSE
)


# Cost-threshold graph

cost_plot <- ggplot(
  threshold_results,
  aes(x = Threshold, y = Total_Cost)
) +
  geom_line(color = "steelblue") +
  geom_point(color = "steelblue", size = 3) +
  geom_vline(
    xintercept = best_threshold,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "KNN Cost Threshold Analysis",
    subtitle = paste(
      "Best Threshold =", best_threshold
    ),
    x = "Classification Threshold",
    y = "Total Estimated Cost"
  ) +
  theme_minimal()

print(cost_plot)

ggsave(
  "outputs/figures/knn_threshold_cost.png",
  plot = cost_plot,
  width = 8,
  height = 5,
  dpi = 300
)


# Evaluate the selected threshold

cost_prediction <- factor(
  ifelse(
    probability >= best_threshold,
    positive,
    negative
  ),
  levels = levels(train_y)
)

cost_cm <- table(
  Actual = test_y,
  Predicted = cost_prediction
)

print(cost_cm)

default_cost <- FN * cost_FN +
  FP * cost_FP

test_cost <- cost_cm[positive, negative] *
  cost_FN +
  cost_cm[negative, positive] *
  cost_FP

print(paste(
  "Default KNN Cost =", default_cost
))

print(paste(
  "Selected Threshold Cost =", test_cost
))

print(paste(
  "Estimated Cost Reduction =",
  default_cost - test_cost
))


# Identify top 100 at-risk customers

risk_results <- data.frame(
  Test_Row = seq_len(nrow(test_set)),
  Churn_Probability = probability
)

# Sort customers by churn risk

risk_results <- risk_results[
  order(
    risk_results$Churn_Probability,
    decreasing = TRUE
  ),
]

top_100 <- head(risk_results, 100)

top_100$Risk_Rank <- seq_len(nrow(top_100))


# Add customer IDs if available

id_path <- "data/processed_data/test_customer_ids.rds"

if (file.exists(id_path)) {
  
  customer_ids <- readRDS(id_path)
  
  stopifnot(
    length(customer_ids) == nrow(test_set),
    !anyNA(customer_ids),
    !anyDuplicated(customer_ids)
  )
  
  top_100$Customer_ID <-
    customer_ids[top_100$Test_Row]
  
} else {
  
  warning(
    "Customer IDs unavailable. Using test row numbers."
  )
}

print(top_100)

write.csv(
  top_100,
  "outputs/tables/knn_top_100_at_risk.csv",
  row.names = FALSE
)


#Final model evaluation summary

cat("\n===== KNN MODEL SUMMARY =====\n")

cat("Best K:", best_k, "\n")
cat("Accuracy:", round(accuracy, 4), "\n")
cat("Precision:", round(precision, 4), "\n")
cat("Recall:", round(recall, 4), "\n")
cat("F1 Score:", round(f1, 4), "\n")
cat("ROC-AUC:", round(auc_value, 4), "\n")
cat("Baseline:", round(baseline_accuracy, 4), "\n")
cat("Best Threshold:", best_threshold, "\n")
cat("Default Cost:", default_cost, "\n")
cat("Optimised Threshold Cost:", test_cost, "\n")

cat("\nKNN model evaluation completed successfully.\n")
