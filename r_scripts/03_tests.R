d <- readRDS("data/processed_data/01_clean_data.rds")
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

cats <- c("Gender", "Region", "Subscription_Plan", "Payment_Method")
chi <- do.call(rbind, lapply(cats, function(v) {
  tab <- table(d[[v]], d$Churn)
  t <- chisq.test(tab)
  data.frame(variable = v, chi_sq = unname(t$statistic), df = unname(t$parameter),
             p = t$p.value, min_expected = min(t$expected),
             cramers_v = sqrt(unname(t$statistic) / (sum(tab) * (min(dim(tab)) - 1))))
}))

nums <- c("Age", "Days_Since_Last_Login", "Customer_Service_Calls", "Monthly_Spend")
wil <- do.call(rbind, lapply(nums, function(v) {
  no <- d[[v]][d$Churn == "No"]
  yes <- d[[v]][d$Churn == "Yes"]
  t <- wilcox.test(yes, no)
  data.frame(variable = v, median_no = median(no), median_yes = median(yes),
             W = unname(t$statistic), p = t$p.value,
             rank_biserial = 2 * unname(t$statistic) / (length(yes) * length(no)) - 1)
}))

chi$p_holm <- p.adjust(chi$p, "holm")
wil$p_holm <- p.adjust(wil$p, "holm")
write.csv(chi, "outputs/tables/chi_square.csv", row.names = FALSE)
write.csv(wil, "outputs/tables/wilcoxon.csv", row.names = FALSE)
print(chi); print(wil)