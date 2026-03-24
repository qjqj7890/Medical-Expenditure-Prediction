# Medical Expenditure Prediction
**Big Data Capstone Design — Final Project**

## Project Overview
This project develops a machine learning binary classification model to predict
households with high medical expenditures. Identifying high-risk households is
critical for proactive healthcare policymaking, efficient resource allocation,
and insurance risk assessment.

## Team Members
Gahyun Kim · Jimin Kim · Siyeon Jeong

## Models and Methodology
We framed the problem as a binary classification task targeting the top tier of
high medical expenditure households, and evaluated the following algorithms:

* **Logistic Regression:** Baseline model used to interpret the influence of
  demographic and health-related features.
* **Random Forest & XGBoost:** Tree-based ensemble methods applied to capture
  non-linear relationships and feature importance.
* **Neural Networks (MLP):** Multi-layer perceptron models tested across
  multiple optimizers (SGD, RMSprop, and Adam).

## Key Findings
* **Final Model:** A Neural Network optimized with Adam achieved the best
  overall balance of Recall, Precision, and AUC.
* **Key Predictors:** Elderly household ratio, presence of chronic diseases,
  stress levels, emergency medical usage, and insurance premiums were the most
  influential features.

## Practical Applications
* **Public Sector:** Policy targeting and early-warning systems for
  high-expenditure households.
* **Insurance Companies:** Enhanced risk assessment and customized product
  development.
* **Healthcare Providers:** Early identification of potential high-cost patients
  for preventive care.

## Repository Structure
* `/data`: Preprocessed medical panel datasets for training and validation.
* `/docs`: Final presentation slides.
* `/src`: Source code for data preprocessing and predictive modeling.