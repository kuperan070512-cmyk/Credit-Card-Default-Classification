# Credit Card Default Classification

## Project Overview

This project investigates the factors associated with credit
card default and compares the predictive performance of
different classification models using R.

## Research Question

How effectively can demographic information, repayment
history and financial characteristics predict credit card
default, and does a deep neural network outperform
traditional classification models?

## Dataset

The dataset used is the 'Default of Credit Card Clients'
dataset obtained from the UCI Machine Learning Repository.

- Observations: 30,000
- Predictors: 23
- Response variable: Credit card default (0 or 1)

## Classification Models

The following classification models were investigated:

1. Logistic Regression (GLM)
2. Linear Discriminant Analysis (LDA)
3. Decision Tree
4. Deep Neural Network

## Data Quality Checks

- Total observations: 30,000
- Total columns: 25
- Missing values: 0
- Duplicated observations: 0
- Duplicated IDs: 0

## Data Preparation

The ID variable was removed as it provided no meaningful
predictive information. Unspecified education and marital
status categories were grouped, and selected categorical
variables were converted into factors.

Predictors were standardised for the deep neural network
using the training dataset's means and standard deviations.

## Data Splitting

Stratified random sampling was performed using a random
seed of 6100 to maintain similar class proportions across
all three datasets.

- Training: 60% (18,000 observations)
- Validation: 20% (6,000 observations)
- Testing: 20% (6,000 observations)

## Final Testing Results

| Model | Accuracy (%) | Sensitivity (%) | Specificity (%) | Balanced Accuracy (%) | AUC |
|       |              |                 |                 |                       |     |
| Logistic Regression | 81.60 | 33.99 | 95.12 | 64.55 | 0.7552 |
| LDA | 81.57 | 36.25 | 94.44 | 65.34 | 0.7525 |
| Decision Tree | 81.62 | 32.33 | 95.61 | 63.97 | 0.6820 |
| Deep Neural Network | 81.57 | 32.71 | 95.44 | 64.07 | 0.7722 |

## Software

- R
- RStudio

## Required R Packages

- MASS
- pROC
- rpart
- rpart.plot
- keras3
- tensorflow

## How to Run the Analysis

1. Download this repository.
2. Open RStudio and set the working directory to the
   project folder.
3. Install the required R packages.
4. Configure Keras with the TensorFlow backend.
5. Ensure credit.csv is in the working directory.
6. Run classification.R from beginning to end.

Software and package information is available in
session_info.txt. Neural network results may vary slightly
between computing environments.

## Repository Contents

- classification.R - Complete R analysis script.
- credit.csv - Original dataset converted to CSV.
- Graphs - Visualisations produced during the analysis.
- model_comparison.csv - Final classification results.
- session_info.txt - Software and package information.

## Dataset Reference

Data from [Default of Credit Card Clients](https://doi.org/10.24432/C55S3H)
by I. Yeh (2009), UCI Machine Learning Repository, licensed under
[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
The original Excel file was converted to CSV.
