

library(dplyr)
library(readr)

profile <- read_csv("outputs/tables/kmeans_cluster_profile.csv", show_col_types = FALSE)

playbook <- profile %>%
  mutate(
    Segment_Name = case_when(
      Cluster == 4 ~ "Dormant Low-Spend",
      Cluster == 1 ~ "High-Friction Support Seekers",
      Cluster == 3 ~ "Active Low-Spend",
      Cluster == 2 ~ "High-Value VIP Spenders"
    ),
    Priority = case_when(
      Cluster %in% c(4, 1) ~ "Critical",
      Cluster == 2 ~ "High (Revenue Protection)",
      Cluster == 3 ~ "Medium (Growth)"
    ),
    Key_Trait = case_when(
      Cluster == 4 ~ "Longest inactivity (138.4 days) & low spend ($48.96)",
      Cluster == 1 ~ "Very high support calls (3.80) & moderate inactivity (81.7 days)",
      Cluster == 3 ~ "Most recently active (42.1 days) & low support friction (1.19 calls)",
      Cluster == 2 ~ "Highest monthly spend ($161.93) but slipping engagement (89.5 days)"
    ),
    Recommended_Action = case_when(
      Cluster == 4 ~ "Automated win-back email/SMS with time-limited reactivation discount",
      Cluster == 1 ~ "Proactive support escalation, root-cause fix, and service recovery credit",
      Cluster == 3 ~ "Cross-sell bundles and loyalty points to lift monthly spend",
      Cluster == 2 ~ "VIP concierge check-in and early-access perks before inactivity worsens"
    )
  ) %>%
  select(Cluster, Segment_Name, Customers, Pct_Base, Churn_Rate_Pct, Priority, Key_Trait, Recommended_Action)

write_csv(playbook, "outputs/tables/segment_playbook.csv")
print(playbook)
message("08_segment_playbook.R completed successfully.")
