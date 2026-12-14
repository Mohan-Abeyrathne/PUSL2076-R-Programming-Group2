for (f in c("r_scripts/00_theme.R", "r_scripts/01_clean.R", "r_scripts/02_plots.R", "r_scripts/03_tests.R")) {
  message("Running ", f)
  source(f)
}
sessionInfo()