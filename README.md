
# Social Media Impact on Life – Statistical Analysis with R

## Project Overview

This project investigates the relationship between social media usage and different aspects of individuals' daily lives through statistical analysis using R.

The analysis focuses on identifying patterns and relationships between social media habits, sleep duration and other indicators like stress and academic performance.

## Dataset
- Source: https://www.kaggle.com/datasets/harishyadav0506/impact-of-social-media-on-life
- Observations: 4,500
- Variables: 16
- Population: students aged 15 - 26
- Analysis environment: RStudio

## Methodology

The project consists of two main statistical analyses:

1. Academic Performance – Continuous Target
- Data exploration and preliminary analysis.
- Data cleaning and missing data imputation.
- Multiple linear regression modelling.
- Model refinement and comparison.
- Generalized Additive Models.
- Outlier detection and influence analysis.
- Bootstrap analysis and model evaluation.

2. Sleep Duration – Binary Target
- Transformation of sleep duration into a binary variable (less than 7 hours / 7 hours or more).
- Exploratory Data Analysis.
- Missing data assessment and imputation.
- Logistic regression modelling.
- Model evaluation and comparison.
- Interpretation of odds ratios and statistical results.

## Project Structure

- scripts/: R scripts used for the analysis.
- outputs/: Project report, visualizations, statistical results and model outputs.

## Key Findings

Academic Performance GPA: 

The analysis suggests that academic performance is associated with sleep duration, perceived stress levels and daily screen usage. The selected regression model explores the relationship between these factors and students' GPA.

<img width="419" height="149" alt="image" src="https://github.com/user-attachments/assets/df3ad6d9-e1f7-44ec-bb90-d1c8c167d414" />



Sleep Duration Target: 

The logistic regression analysis investigates what changes between students that sleep more or less than 7 hours; students that spend a lot of time on screen and are stressed tend to sleep less than 7 hours, students that have a high academic performance sleep more than 7 hours.

<img width="496" height="215" alt="image" src="https://github.com/user-attachments/assets/c78c19e0-b50f-490d-995d-9f0993600b84" />


## Author

Beatrice Sciam  
Statistics and Information Management Student  
University of Milano-Bicocca
