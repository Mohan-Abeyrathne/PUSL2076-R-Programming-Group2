
# E-Commerce Customer Churn Analysis

## PUSL2076 – R Programming | Group 2

## Project Overview

This project analyses e-commerce customer behaviour to identify
factors influencing customer churn, predict at-risk customers,
and develop customer segmentation strategies using R.

The project applies data cleaning, feature engineering,
exploratory data analysis, machine learning classification,
and clustering techniques to support customer retention
and business decision-making.

## Project Objectives

- Clean and preprocess the customer dataset.
- Identify important factors influencing customer churn.
- Perform exploratory data analysis and statistical testing.
- Predict customer churn using K-Nearest Neighbors (KNN).
- Evaluate classification model performance.
- Segment customers using K-Means clustering.
- Provide data-driven business recommendations.

## Technologies Used

- R Programming
- RStudio
- Git and GitHub
- tidyverse
- ggplot2
- caret
- class
- pROC
- cluster
- corrplot

## Project Structure

```text
PUSL2076-R-Programming-Group2/
│
├── data/
│   ├── raw_data/
│   └── processed_data/
│
├── r_scripts/
│   ├── 00_theme.R
│   ├── 01_data_audit.R
│   ├── 02_data_cleaning.R
│   ├── 02_plots.R
│   ├── 03_feature_engineering.R
│   ├── 03_tests.R
│   ├── 05_classification_knn.R
│   ├── 06_model_evaluation_knn.R
│   ├── 07_clustering_kmeans.R
│   └── 08_segment_playbook.R
│
├── outputs/
│   ├── figures/
│   ├── models/
│   └── tables/
│
├── report/
├── installations.R
├── run_all.R
├── PUSL2076-R-Programming-Group2.Rproj
├── .gitignore
└── README.md
```

## Installation and Setup

### 1. Prerequisites

Ensure the following software is installed:

- R
- RStudio
- Git (optional)

### 2. Open the Project

Open the following file using RStudio:


`PUSL2076-R-Programming-Group2.Rproj` 


This automatically sets the working directory
to the project root.

### 3. Install Required Packages

Run the following command in the RStudio console:

```
source("installations.R")

```

### 4. Run the Entire Project

Execute the following command:

```

source("run_all.R")

```

This executes the project scripts in their defined order
and generates the analytical outputs.

## Machine Learning Models

### K-Nearest Neighbors (KNN)

KNN is used to predict whether a customer is likely to churn.

The classification process includes:

- Feature standardization
- Stratified training and testing datasets
- Cross-validation
- Hyperparameter tuning
- Optimal K selection
- Model performance evaluation
- Cost-sensitive threshold analysis
- Identification of the top 100 at-risk customers

Evaluation metrics:

- Accuracy
- Precision
- Recall
- F1-score
- ROC-AUC

### K-Means Clustering

K-Means clustering is used to segment customers based
on similar characteristics and behavioural patterns.

The clustering process includes:

- Feature scaling
- Elbow method
- Silhouette analysis
- Optimal cluster selection
- Customer profiling
- Business recommendations

## Project Outputs

Generated outputs are stored in the following directories:

| Directory | Description |
|---|---|
| outputs/figures/ | Graphs and visualizations |
| outputs/tables/ | Statistical and analytical results |
| outputs/models/ | Saved machine learning models |
| data/processed_data/ | Processed datasets |
| report/ | Project report and documentation |

## Team Responsibilities

| Member | Role |
|---|---|
| Member 1 | Project Lead and Report Integration |
| Member 2 | Data Quality and Cleaning |
| Member 3 | Feature Engineering and Literature Review |
| Member 4 | Exploratory Data Analysis and Visualization |
| Member 5 | KNN Classification, Tuning and Evaluation |
| Member 6 | K-Means Clustering and Business Insights |

## Reproducibility

A random seed of 2026 is specified for reproducible
data partitioning and machine learning procedures.

The project uses relative file paths to support execution
across different computers.

## Academic Purpose

This project was developed as a group coursework submission
for the PUSL2076 R Programming module.

## Contributors

- Member 1 : 27109032 - Chandula De Silva 
- Member 2 : 27109056 - Rathnayake Abeyrathne
- Member 3 : 27109063 - Awishka Sripad 
- Member 4 : 27109054 - Thasanda Subawikrama 
- Member 5 : 27109042 - Thevindu Kalhara 
- Member 6 : 27109046 - Chamath Perera 
