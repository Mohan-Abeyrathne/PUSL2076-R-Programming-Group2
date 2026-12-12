library(tidyverse)
library(stringr)
library(scales)

raw <- read_csv("data/raw_data/ecommerce_churn_raw.csv", show_col_types = FALSE)

#summary of data
view(raw)
print(dim(raw))
head(raw)
tail(raw)

str(raw)

colnames(raw)

#check the quality of data inside the dataset

print(colSums(is.na(raw)))

total_duplicates<-sum(duplicated(raw))
print(total_duplicates)

summary(raw)

print(paste("Rows:", nrow(raw), "| Columns:", ncol(raw)))
print(glimpse(raw))

# Count duplicates
audit_tbl <- tibble(
  Issue = c(
    "Exact duplicate rows",
    "Repeated Customer_IDs",
    "Missing Payment_Method (NA)",
    "Blank Payment_Method strings",
    "Missing Age (NA)",
    "Age <= 0",
    "Age > 100",
    "Customer_Service_Calls < 0",
    "Monthly_Spend < 0",
    "Monthly_Spend == 0",
    "Monthly_Spend > 1000",
    "Region inconsistent case",
    "Subscription_Plan inconsistent case"
  ),
  Count = c(
    sum(duplicated(raw)),
    sum(duplicated(raw$Customer_ID)),
    sum(is.na(raw$Payment_Method)),
    sum(!is.na(raw$Payment_Method) & str_trim(raw$Payment_Method) == ""),
    sum(is.na(raw$Age)),
    sum(raw$Age <= 0, na.rm = TRUE),
    sum(raw$Age > 100, na.rm = TRUE),
    sum(raw$Customer_Service_Calls < 0, na.rm = TRUE),
    sum(raw$Monthly_Spend < 0, na.rm = TRUE),
    sum(raw$Monthly_Spend == 0, na.rm = TRUE),
    sum(raw$Monthly_Spend > 1000, na.rm = TRUE),
    sum(!is.na(raw$Region) & raw$Region != str_to_title(str_trim(raw$Region))),
    sum(!is.na(raw$Subscription_Plan) & raw$Subscription_Plan != str_to_title(str_trim(raw$Subscription_Plan)))
  )
)

print(audit_tbl)

