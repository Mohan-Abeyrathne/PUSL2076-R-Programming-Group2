d <- readRDS("data/processed_data/01_clean_data.rds")
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

save_fig <- function(p, name) {
  ggsave(file.path("outputs/figures", paste0(name, ".png")), p + theme_churn(),
         width = 16, height = 10, units = "cm", dpi = 300, bg = "white")
}
label <- function(x) gsub("_", " ", x)

save_fig(ggplot(d, aes(Churn, fill = Churn)) + geom_bar() +
           scale_fill_manual(values = palette_churn) +
           labs(title = "Customers by churn status", y = "Customers"), "01_churn_count")


cats <- c("Gender", "Region", "Subscription_Plan", "Payment_Method")
for (i in seq_along(cats)) {
  s <- d |> group_by(group = .data[[cats[i]]]) |>
    summarise(rate = mean(Churn == "Yes"), n = n())
  p <- ggplot(s, aes(rate, group)) +
    geom_col(fill = palette_churn[["Yes"]]) +
    geom_text(aes(label = paste0(scales::percent(rate, 0.1), " (n=", n, ")")),
              hjust = 1.05, colour = "#679991", size = 3) +
    scale_x_continuous(labels = scales::percent) +
    labs(title = paste("Churn rate by", label(cats[i])), x = "Churn rate", y = NULL)
  save_fig(p, sprintf("%02d_rate_%s", i + 1, cats[i]))
}


nums <- c("Age", "Days_Since_Last_Login", "Customer_Service_Calls", "Monthly_Spend")
for (i in seq_along(nums)) {
  p <- ggplot(d, aes(Churn, .data[[nums[i]]], fill = Churn)) +
    geom_boxplot(show.legend = FALSE) +
    scale_fill_manual(values = palette_churn) +
    labs(title = paste(label(nums[i]), "by churn status"), y = label(nums[i]))
  save_fig(p, sprintf("%02d_box_%s", i + 5, nums[i]))
}

s <- d |> group_by(days = cut_width(Days_Since_Last_Login, 30, boundary = 0)) |>
  summarise(rate = mean(Churn == "Yes"))
save_fig(ggplot(s, aes(days, rate)) + geom_col(fill = palette_churn[["Yes"]]) +
           scale_y_continuous(labels = scales::percent) +
           labs(title = "Churn rate by days since last login", x = "Days", y = "Churn rate"),
         "10_rate_login")

save_fig(ggplot(d, aes(Monthly_Spend, fill = Churn)) + geom_density(alpha = 0.5) +
           scale_fill_manual(values = palette_churn) +
           labs(title = "Monthly spend distribution", x = "Monthly spend", y = "Density"),
         "11_density_spend")

s <- d |> group_by(Subscription_Plan, Region) |>
  summarise(rate = mean(Churn == "Yes"), .groups = "drop")
save_fig(ggplot(s, aes(Region, Subscription_Plan, fill = rate)) + geom_tile() +
           geom_text(aes(label = scales::percent(rate, 0.1))) +
           scale_fill_gradient(low = "white", high = palette_churn[["Yes"]],
                               labels = scales::percent) +
           labs(title = "Churn rate by plan and region", y = "Plan", fill = "Churn rate"),
         "12_heat_plan_region")

m <- as.data.frame(as.table(cor(d[nums], method = "spearman")))
save_fig(ggplot(m, aes(Var1, Var2, fill = Freq)) + geom_tile() +
           geom_text(aes(label = sprintf("%.2f", Freq))) +
           scale_fill_gradient2(low = palette_churn[["No"]], high = palette_churn[["Yes"]],
                                limits = c(-1, 1)) +
           scale_x_discrete(labels = label, guide = guide_axis(n.dodge = 2)) +
           scale_y_discrete(labels = label) +
           labs(title = "Spearman correlations", x = NULL, y = NULL, fill = "rho"),
         "13_correlation")