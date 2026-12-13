## 4. Feature Engineering

Six new features were created using base R to represent customer behaviour. Age, inactivity and support calls were grouped into categories to support customer segmentation. Monthly spending was log-transformed, while an interaction between inactivity and support calls and an adjusted spending-per-call measure were also created.

Customer ID was removed from the predictors. The dataset was divided into 8,000 training and 2,000 testing records using stratified sampling with seed 2026. Numerical features were scaled using training means and standard deviations to avoid scaling-related leakage. The original unscaled datasets were also retained. Validation confirmed no missing values or overlapping customers. However, imputation before splitting remains a potential source of leakage. A feature dictionary was produced to document each calculation and its purpose.
