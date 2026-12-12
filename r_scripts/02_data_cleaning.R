library(tidyverse)

# mode
get_mode <- function(x) {
  x_non_na <- x[!is.na(x) & str_squish(as.character(x)) != ""]
  if (length(x_non_na) == 0) return(NA_character_)
  ux <- unique(x_non_na)
  ux[which.max(tabulate(match(x_non_na, ux)))]
}

#median
impute_median <- function(x, round_result = FALSE) {
  med_val <- median(x, na.rm = TRUE)
  if (round_result) med_val <- round(med_val)
  if_else(is.na(x), med_val, x)
}

raw_df <- read_csv("data/raw_data/ecommerce_churn_raw.csv", show_col_types = FALSE)
stopifnot(all(raw_df$Churn %in% c(0, 1)))

#remove duplicates
dedup_df <- raw_df %>% distinct()
cat("Rows after removing exact duplicates:", nrow(dedup_df),
    "(removed:", nrow(raw_df) - nrow(dedup_df), ")\n")


staged_df <- dedup_df %>%
  mutate(
    across(where(is.character), ~ na_if(str_squish(.x), "")),
    
    Region            = str_to_title(Region),
    Subscription_Plan = str_to_title(Subscription_Plan),
    Gender            = str_to_title(Gender),
    
    Age_Invalid_Flag   = is.na(Age) | Age < 18 | Age > 100,
    Calls_Invalid_Flag = is.na(Customer_Service_Calls) | Customer_Service_Calls < 0,
    Spend_Invalid_Flag = is.na(Monthly_Spend) | Monthly_Spend < 0 | Monthly_Spend > 1000,
    Login_Invalid_Flag = is.na(Days_Since_Last_Login) | Days_Since_Last_Login < 0,
    
    Age                    = if_else(Age_Invalid_Flag,   NA_real_, as.numeric(Age)),
    Customer_Service_Calls = if_else(Calls_Invalid_Flag, NA_real_, as.numeric(Customer_Service_Calls)),
    Monthly_Spend          = if_else(Spend_Invalid_Flag, NA_real_, as.numeric(Monthly_Spend)),
    Days_Since_Last_Login  = if_else(Login_Invalid_Flag, NA_real_, as.numeric(Days_Since_Last_Login))
  )

#impute
overall_spend_med <- median(staged_df$Monthly_Spend, na.rm = TRUE)

clean_df <- staged_df %>%
  group_by(Subscription_Plan) %>%
  mutate(
    plan_med_spend = median(Monthly_Spend, na.rm = TRUE),
    Monthly_Spend = if_else(
      is.na(Monthly_Spend),
      if_else(!is.na(plan_med_spend), plan_med_spend, overall_spend_med),
      Monthly_Spend
    )
  ) %>%
  ungroup() %>%
  select(-plan_med_spend) %>%
  mutate(
    Age                    = impute_median(Age),
    Customer_Service_Calls = impute_median(Customer_Service_Calls, round_result = TRUE),
    Days_Since_Last_Login  = impute_median(Days_Since_Last_Login),
    
    Payment_Method    = if_else(is.na(Payment_Method), "Unknown", Payment_Method),
    Region            = if_else(is.na(Region), get_mode(Region), Region),
    Subscription_Plan = if_else(is.na(Subscription_Plan), get_mode(Subscription_Plan), Subscription_Plan),
    Gender            = if_else(is.na(Gender), get_mode(Gender), Gender),
    
    Region            = factor(Region),
    Subscription_Plan = factor(Subscription_Plan),
    Payment_Method    = factor(Payment_Method),
    Gender            = factor(Gender),
    Churn             = factor(Churn, levels = c(0, 1), labels = c("No", "Yes"))
  )

saveRDS(clean_df, "data/processed_data/01_clean_data.rds")


#check cleaned data
cleaning_summary_tbl <- tibble(
  Metric = c(
    "Raw dataset rows",
    "Rows after exact deduplication",
    "Exact duplicate rows removed",
    "Final cleaned rows",
    "Final cleaned columns",
    "Age_Invalid_Flag count (before cleaning)",
    "Calls_Invalid_Flag count (before cleaning)",
    "Spend_Invalid_Flag count (before cleaning)",
    "Login_Invalid_Flag count (before cleaning)",
    "Total remaining NAs in cleaned dataset",
    "Churn = No count",
    "Churn = Yes count"
  ),
  Value = c(
    nrow(raw_df),
    nrow(dedup_df),
    nrow(raw_df) - nrow(dedup_df),
    nrow(clean_df),
    ncol(clean_df),
    sum(staged_df$Age_Invalid_Flag, na.rm = TRUE),
    sum(staged_df$Calls_Invalid_Flag, na.rm = TRUE),
    sum(staged_df$Spend_Invalid_Flag, na.rm = TRUE),
    sum(staged_df$Login_Invalid_Flag, na.rm = TRUE),
    sum(is.na(clean_df)),
    sum(clean_df$Churn == "No", na.rm = TRUE),
    sum(clean_df$Churn == "Yes", na.rm = TRUE)
  )
)

cleaning_summary_tbl

write_csv(cleaning_summary_tbl, "outputs/tables/02_data_cleaning_summary.csv")


before_cleaning <- read_csv("outputs/tables/01_data_quality_audit.csv", show_col_types = FALSE)
summary_tbl <- read_csv("outputs/tables/02_data_cleaning_summary.csv", show_col_types = FALSE)

view(summary_tbl)
view(before_cleaning)