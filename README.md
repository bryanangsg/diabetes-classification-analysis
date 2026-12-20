# Diabetes Classification Analysis

An R-based statistical analysis project investigating factors associated with diabetes and comparing three classification models: **K-Nearest Neighbors (KNN), Decision Trees and Logistic Regression**.

**[View Statistical Report](Diabetes%20Classification%20Report.pdf)**

## Project Overview

- **Exploratory Data Analysis:** Descriptive statistics, visualisations, conditional probabilities and odds ratios.
- **Data Preprocessing:** Reclassification of smoking history, categorical encoding and feature standardisation.
- **Classification Modelling:** KNN, Decision Trees and Logistic Regression.
- **Model Evaluation:** Comparison using sensitivity (TPR), accuracy, ROC curves and AUC.

## Project Structure

```text
diabetes-classification-analysis/
├── diabetes-dataset.csv
├── diabetes_classification.R
├── Diabetes Classification Report.pdf
└── README.md
```

## Setup & Reproduction

**1. Download the project**

Click **Code → Download ZIP** on GitHub and extract the files.

**2. Install R dependencies**

Open R or RStudio and run:

```r
install.packages(c("ROCR", "class", "rpart", "rpart.plot"))
```

**3. Run the analysis**

Open `diabetes_classification.R` in RStudio, set the working directory to the extracted project folder and execute the script. The script will load the included `diabetes-dataset.csv`.

## Data Source

Diabetes classification dataset attributed to Mohammed Mustafa.
