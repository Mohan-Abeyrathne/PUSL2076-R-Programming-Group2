#member5 - KNN Classification
library(class)
library(pROC)
library(ggplot2)

set.seed(2026)

#Import the datasets

train_set <- readRDS("data/processed_data/train.rds")
test_set <- readRDS("data/processed_data/test.rds")


#Understand the dataset

head(train_set)
str(train_set)
colnames(train_set)

print(dim(train_set))
print(dim(test_set))

print(table(train_set$Churn))
print(colSums(is.na(train_set)))


#Convert target variable into factor

train_set$Churn <- as.factor(train_set$Churn)

test_set$Churn <- factor(
  test_set$Churn,
  levels = levels(train_set$Churn)
)

print(levels(train_set$Churn))

positive <- "Yes"
negative <- "No"

stopifnot(
  setequal(levels(train_set$Churn),
           c(negative, positive)),
  !anyNA(train_set),
  !anyNA(test_set)
)


#Separate features and target

train_x <- subset(train_set, select = -Churn)
test_x <- subset(test_set, select = -Churn)

train_y <- train_set$Churn
test_y <- test_set$Churn


#Encode categorical features

encode_data <- function(train, test) {
  
  x_train <- NULL
  x_test <- NULL
  
  for (name in names(train)) {
    
    if (is.numeric(train[[name]])) {
      
      x_train <- cbind(x_train, train[[name]])
      x_test <- cbind(x_test, test[[name]])
      
    } else {
      
      categories <- unique(
        as.character(train[[name]])
      )
      
      for (category in categories) {
        
        x_train <- cbind(
          x_train,
          as.integer(train[[name]] == category)
        )
        
        x_test <- cbind(
          x_test,
          as.integer(test[[name]] == category)
        )
      }
    }
  }
  
  return(list(
    train = x_train,
    test = x_test
  ))
}


# Feature scaling

prepare_data <- function(train, test) {
  
  encoded <- encode_data(train, test)
  
  x_train <- encoded$train
  x_test <- encoded$test
  
  # Remove columns with zero standard deviation
  keep <- apply(x_train, 2, sd) > 0
  
  x_train <- x_train[, keep, drop = FALSE]
  x_test <- x_test[, keep, drop = FALSE]
  
  # Scale training features
  train_scale <- scale(x_train)
  
  test_scale <- scale(
    x_test,
    center = attr(train_scale, "scaled:center"),
    scale = attr(train_scale, "scaled:scale")
  )
  
  return(list(
    train = train_scale,
    test = test_scale
  ))
}


# Calculate initial K value

initial_k <- sqrt(NROW(train_set))

print(paste("Initial K =", initial_k))

k_values <- c(1, 3, 5, 7, 9, 11, 15, 21, 31, 51, 71, 89)


# Create five stratified cross-validation folds

set.seed(2026)

folds <- integer(nrow(train_set))

for (label in levels(train_y)) {
  
  index <- which(train_y == label)
  
  folds[index] <- sample(
    rep(1:5, length.out = length(index))
  )
}


#Function to calculate churn probability

churn_probability <- function(prediction) {
  
  votes <- attr(prediction, "prob")
  
  probability <- ifelse(prediction == positive, votes,1 - votes)
  
  return(probability)
}


#Create a table to store tuning results

results <- data.frame(K = k_values, Accuracy = 0, AUC = 0)

cv_scores <- matrix( NA_real_, nrow = nrow(train_set), ncol = length(k_values))


#KNN cross-validation

for (i in 1:5) {
  
  # Separate training and validation folds
  
  prepared <- prepare_data(
    train_x[folds != i, , drop = FALSE],
    train_x[folds == i, , drop = FALSE]
  )
  
  fold_train_y <- train_y[folds != i]
  fold_valid_y <- train_y[folds == i]
  
  # Test different K values
  
  for (j in seq_along(k_values)) {
    
    classifier_knn <- knn(
      train = prepared$train,
      test = prepared$test,
      cl = fold_train_y,
      k = k_values[j],
      prob = TRUE
    )
    
    probability <- churn_probability(classifier_knn)
    
    # Calculate accuracy
    
    misClassError <- mean(classifier_knn != fold_valid_y)
    
    accuracy <- 1 - misClassError
    
    # Calculate ROC-AUC
    
    roc_result <- roc(
      fold_valid_y,
      probability,
      levels = c(negative, positive),
      direction = "<",
      quiet = TRUE
    )
    
    auc_value <- as.numeric(auc(roc_result))
    
    # Store results
    
    results$Accuracy[j] <-
      results$Accuracy[j] + accuracy / 5
    
    results$AUC[j] <-
      results$AUC[j] + auc_value / 5
    
    cv_scores[folds == i, j] <- probability
  }
  
  print(paste("Completed fold", i))
}

print(results)


# Select the best K

best_index <- which.max(results$AUC)

best_k <- results$K[best_index]

print(paste("Best K =", best_k))

print(paste("Best cross-validation AUC =",results$AUC[best_index]))


# Create output directories

dir.create(
  "outputs/models",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


#KNN tuning graph using ggplot2

tuning_plot <- ggplot(
  results,
  aes(x = K, y = AUC)
) +
  geom_line(color = "steelblue") +
  geom_point(color = "steelblue", size = 3) +
  geom_vline(
    xintercept = best_k,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "KNN Hyperparameter Tuning",
    subtitle = paste("Best K =", best_k),
    x = "K Value",
    y = "Cross-validation ROC-AUC"
  ) +
  theme_minimal()

print(tuning_plot)

ggsave(
  "outputs/figures/knn_tuning.png",
  plot = tuning_plot,
  width = 8,
  height = 5,
  dpi = 300
)

# Save KNN tuning results

write.csv(results,
  "outputs/tables/knn_tuning_results.csv",row.names = FALSE)

#Save KNN model information

knn_model <- list(
  train_x = train_x,
  train_y = train_y,
  best_k = best_k,
  positive = positive,
  negative = negative,
  cv_probability = cv_scores[, best_index],
  encode_data = encode_data,
  prepare_data = prepare_data,
  churn_probability = churn_probability
)

saveRDS(knn_model, "outputs/models/knn_models.rds")

cat("KNN classification completed successfully.\n")
