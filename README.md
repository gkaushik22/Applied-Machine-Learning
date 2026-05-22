# Applied Machine Learning: Bank Marketing Campaign

## Overview
This project applies **machine learning techniques in R** to analyze and predict customer responses to a Portuguese banking marketing campaign. The objective is to predict whether a client will subscribe to a term deposit based on demographic, financial, and contact data.

---

## Dataset
- Portuguese bank marketing dataset (CSV format).  
- Attributes include client demographics, economic indicators, and details of previous campaigns.  
- Target variable: subscription to a term deposit (`yes`/`no`).

---

## Features
- Data preprocessing: handling missing values, scaling numeric variables, encoding categorical variables.  
- Exploratory Data Analysis (EDA) for feature selection and understanding relationships.  
- Dimensionality reduction (PCA) to handle multicollinearity.  
- Addressing class imbalance using appropriate R techniques.

---

## Model Implementation
- Implemented using **R and R Studio**.  
- Models built:
  - Logistic Regression
  - Decision Trees
  - Random Forest
  - Gradient Boosting
  - k-Nearest Neighbors (kNN)  
- Feature engineering focused on attributes like contact duration, previous campaign outcomes, and financial variables.  
- Cross-validation and model tuning performed to optimize performance.

---

## Results
- Evaluated models using **accuracy, precision, recall, and F1-score**.  
- Random Forest and Gradient Boosting provided the highest predictive performance.  
- Insights derived for business decision-making and targeted marketing campaigns.

---

## Tools & Technologies
- **R**, **R Studio**  
- Packages: `caret`, `randomForest`, `rpart`, `ggplot2`, `dplyr`  
- CSV for dataset storage and handling  

---

## Usage
1. Clone the repository.
2. Open the R project or scripts in R Studio.
3. Execute preprocessing scripts, then run the modeling scripts.
4. Analyze evaluation metrics and visualizations to interpret results.

---

## Author
**Kaushik Gupta**  
BSc (Hons) Computing, The British College  
Email: kaushikgupta108@gmail.com
