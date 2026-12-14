
# 07_clustering_kmeans.R
# M6: Unsupervised Customer Segmentation (K-Means) & Churn Validation


library(dplyr)
library(tidyr)
library(ggplot2)
library(cluster)
library(readr)

# Load shared visual theme & palette
source("r_scripts/00_theme.R")

# Ensure output directories exist
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

# 1. Load engineered dataset
df <- readRDS("data/processed_data/features_data.rds")

# 2. Select core numeric features (excluding Churn & collinear derived duplicates)
num_cols <- c(
  "Age",
  "Days_Since_Last_Login",
  "Customer_Service_Calls",
  "Monthly_Spend"
)

# Independently scale numeric variables (z-score standardization)
X_scaled <- scale(df[, num_cols])
dist_mat <- dist(X_scaled)

# Compute Euclidean distance matrix once for exact silhouette evaluation
dist_mat <- dist(X_scaled)

# 3. Evaluate k = 2 to 8 (Elbow WSS + Average Silhouette Width)
k_values <- 2:8
k_results <- data.frame(
  k = k_values,
  tot_withinss = numeric(length(k_values)),
  avg_silhouette = numeric(length(k_values))
)

for (i in seq_along(k_values)) {
  k <- k_values[i]

  km_tmp <- kmeans(X_scaled, centers = k, nstart = 25,
                   iter.max = 500, algorithm = "Lloyd")
  
  sil <- silhouette(km_tmp$cluster, dist_mat)

  k_results$tot_withinss[i] <- km_tmp$tot.withinss
  k_results$avg_silhouette[i] <- mean(sil[, 3])
}

write_csv(k_results, "outputs/tables/kmeans_k_selection.csv")
print(k_results)

# 4. Fit final K-Means model (adjust k_opt after inspecting elbow + silhouette)

km_final <- kmeans(X_scaled, centers = k_opt, nstart = 25,
                   iter.max = 500, algorithm = "Lloyd")

df_clustered <- df %>%
  mutate(Cluster = factor(km_final$cluster))

# 5. Profile clusters & validate against actual Churn rate
cluster_profile <- df_clustered %>%
  group_by(Cluster) %>%
  summarise(
    Customers = n(),
    Pct_Base = round(100 * n() / nrow(df_clustered), 1),
    Churn_Rate_Pct = round(100 * mean(Churn == "Yes"), 1),
    Mean_Age = round(mean(Age, na.rm = TRUE), 1),
    Mean_Days_Inactive = round(mean(Days_Since_Last_Login, na.rm = TRUE), 1),
    Mean_Service_Calls = round(mean(Customer_Service_Calls, na.rm = TRUE), 2),
    Mean_Monthly_Spend = round(mean(Monthly_Spend, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(Churn_Rate_Pct))

write_csv(cluster_profile, "outputs/tables/kmeans_cluster_profile.csv")
print(cluster_profile)

# 6. Visualisations (300 dpi, matching M4's theme_churn)

# 6a. Elbow Plot
p_elbow <- ggplot(k_results, aes(x = k, y = tot_withinss)) +
  geom_line(color = palette_churn[["No"]], linewidth = 1) +
  geom_point(color = palette_churn[["Yes"]], size = 3) +
  scale_x_continuous(breaks = k_values) +
  labs(
    title = "K-Means Elbow Method: Within-Cluster Sum of Squares",
    subtitle = "Evaluated across k = 2 to 8 (nstart = 25, seed = 2026)",
    x = "Number of Clusters (k)",
    y = "Total Within-Cluster Sum of Squares (WSS)"
  ) +
  theme_churn()

ggsave("outputs/figures/kmeans_elbow.png", p_elbow, width = 7, height = 4.5, dpi = 300)

# 6b. Silhouette Plot
p_sil <- ggplot(k_results, aes(x = k, y = avg_silhouette)) +
  geom_line(color = palette_churn[["No"]], linewidth = 1) +
  geom_point(color = palette_churn[["Yes"]], size = 3) +
  scale_x_continuous(breaks = k_values) +
  labs(
    title = "K-Means Cluster Separation: Average Silhouette Width",
    subtitle = "Higher values indicate better-defined cluster boundaries",
    x = "Number of Clusters (k)",
    y = "Average Silhouette Width"
  ) +
  theme_churn()

ggsave("outputs/figures/kmeans_silhouette.png", p_sil, width = 7, height = 4.5, dpi = 300)

# 6c. 2D PCA Cluster Projection
pca_res <- prcomp(X_scaled)
pca_df <- data.frame(
  PC1 = pca_res$x[, 1],
  PC2 = pca_res$x[, 2],
  Cluster = df_clustered$Cluster
)
var_exp <- round(100 * summary(pca_res)$importance[2, 1:2], 1)

p_pca <- ggplot(pca_df, aes(x = PC1, y = PC2, color = Cluster)) +
  geom_point(alpha = 0.35, size = 1.2) +
  labs(
    title = paste0("Customer Segments Projected onto First Two Principal Components (k = ", k_opt, ")"),
    x = paste0("PC1 (", var_exp[1], "% variance)"),
    y = paste0("PC2 (", var_exp[2], "% variance)"),
    color = "Cluster"
  ) +
  theme_churn()

ggsave("outputs/figures/kmeans_pca_clusters.png", p_pca, width = 7.5, height = 5, dpi = 300)

# 6d. Churn Rate by Cluster (Validation)
overall_churn <- round(100 * mean(df_clustered$Churn == "Yes"), 1)

p_churn <- ggplot(cluster_profile, aes(x = reorder(Cluster, -Churn_Rate_Pct), y = Churn_Rate_Pct)) +
  geom_col(fill = palette_churn[["Yes"]], width = 0.6) +
  geom_hline(yintercept = overall_churn, linetype = "dashed", color = palette_churn[["No"]], linewidth = 0.8) +
  geom_text(aes(label = paste0(Churn_Rate_Pct, "%")), vjust = -0.5, size = 3.5, fontface = "bold") +
  annotate("text", x = Inf, y = overall_churn + 1.5, hjust = 1.05,
           label = paste0("Overall Churn: ", overall_churn, "%"),
           color = palette_churn[["No"]], size = 3.2) +
  ylim(0, max(cluster_profile$Churn_Rate_Pct) + 8) +
  labs(
    title = "Observed Churn Rate by K-Means Customer Segment",
    subtitle = "Clusters formed without Churn label; dashed line shows overall baseline",
    x = "Customer Cluster",
    y = "Churn Rate (%)"
  ) +
  theme_churn()

ggsave("outputs/figures/kmeans_churn_by_cluster.png", p_churn, width = 7, height = 4.5, dpi = 300)

message("07_clustering_kmeans. successfully.")

