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

#boxplot1 for raw age
age_box_df <- raw %>%
  filter(!is.na(Age))

p_age_box <- ggplot(age_box_df, aes(x = "", y = Age)) +
  geom_boxplot(fill = "#1F7A8C", alpha = 0.75, outlier.color = "#E76F51", outlier.size = 1.8) +
  geom_hline(yintercept = c(18, 100), linetype = "dashed", color = "#B23A48") +
  labs(
    title = "Raw Age boxplot highlights outliers",
    subtitle = "Points beyond whiskers show extreme/invalid values before cleaning",
    x = NULL,
    y = "Age (Raw)"
  ) +
  theme_minimal(base_size = 12)
print(p_age_box)


#scatterplot1 for Customer_Service_Calls
calls_plot_df <- raw %>%
  mutate(Row_Index = row_number()) %>%
  filter(!is.na(Customer_Service_Calls))

p_calls_issues <- ggplot(calls_plot_df, aes(x = Row_Index, y = Customer_Service_Calls)) +
  geom_point(alpha = 0.45, size = 1.85, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red", linewidth = 1.0) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Customer_Service_Calls shows negative and extreme values before cleaning",
    subtitle = "Scatterplot across raw records highlights impossible negative calls",
    x = "Row Index (Raw Dataset)",
    y = "Customer_Service_Calls (Raw)"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

print(p_calls_issues)