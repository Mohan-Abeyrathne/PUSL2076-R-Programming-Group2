## Unsupervised Customer Segmentation (K-Means)

To uncover natural customer segments without supervision, K-Means clustering was applied to four core behavioural variables—Age, Days Since Last Login, Customer Service Calls, and Monthly Spend—excluding the `Churn` label to prevent target leakage. Because K-Means relies on Euclidean distance, all features were independently z-score standardised so wider-range variables would not dominate distance calculations.

Candidate solutions across $k = 2$ to $8$ were evaluated using `nstart = 25` and `set.seed(2026)` for stability and reproducibility. Total within-cluster sum of squares declined sharply through $k = 4$ (32,504 to 23,669) before flattening, while average silhouette width peaked only marginally at $k = 5$ (0.203) versus $k = 4$ (0.198). Selecting $k = 4$ balanced statistical compactness with clear operational manageability.

Honestly reporting cluster separation, an average silhouette width of 0.198 reflects moderate geometric overlap—common in continuous e-commerce data where spherical K-Means boundaries only approximate real behaviour. Nevertheless, external validation against observed churn rates confirmed strong business utility: churn spanned 23.1 percentage points across segments, separating two critical-risk groups—Dormant Low-Spend (87.8%) and High-Friction Support Seekers (86.7%)—from Active Low-Spend (65.8%) and High-Value VIP Spenders (64.7%).

### Customer Segment Retention Playbook

| Cluster | Segment Name | Customers (% Base) | Churn Rate | Priority | Key Defining Trait | Recommended Retention Action |
| :---: | :--- | :---: | :---: | :--- | :--- | :--- |
| **4** | Dormant Low-Spend | 3,073 (30.7%) | 87.8% | Critical | Longest inactivity (138.4 days) & low spend ($48.96) | Automated win-back email/SMS with time-limited reactivation discount |
| **1** | High-Friction Support Seekers | 1,923 (19.2%) | 86.7% | Critical | Very high support calls (3.80) & moderate inactivity (81.7 days) | Proactive support escalation, root-cause fix, and service recovery credit |
| **3** | Active Low-Spend | 2,878 (28.8%) | 65.8% | Medium (Growth) | Most recently active (42.1 days) & low support friction (1.19 calls) | Cross-sell bundles and loyalty points to lift monthly spend |
| **2** | High-Value VIP Spenders | 2,126 (21.3%) | 64.7% | High (Revenue Protection) | Highest monthly spend ($161.93) but slipping engagement (89.5 days) | VIP concierge check-in and early-access perks before inactivity worsens |
