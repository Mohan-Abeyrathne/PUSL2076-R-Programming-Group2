# Run all project scripts in order

scripts <- c(
  "r_scripts/00_theme.R",
  "r_scripts/01_data_audit.R",
  "r_scripts/02_data_cleaning.R",
  "r_scripts/03_feature_engineering.R",
  "r_scripts/02_plots.R",
  "r_scripts/03_tests.R",
  "r_scripts/05_classification_knn.R",
  "r_scripts/06_model_evaluation_knn.R",
  "r_scripts/07_clustering_kmeans.R",
  "r_scripts/08_segment_playbook.R"
)

for (f in scripts) {
  message("Running: ", f)
  source(f)
}

sessionInfo()

message("All scripts completed successfully!")