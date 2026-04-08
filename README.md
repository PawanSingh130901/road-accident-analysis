# Road Accident Analysis

## Course
BCSE207L - Programming for Data Science | VIT Vellore | Winter 2025-26

## Problem Statement
Analysis of UK road accident data to identify patterns in severity,
weather, time, and road conditions using R and Power BI.

## Dataset
UK Government Road Safety Data (STATS19)
Source: https://www.data.gov.uk/dataset/cb7ae6f0-4be6-4935-9277-47e5ce24a11f/road-safety-data

Files used:
- dft-road-casualty-statistics-collision-last-5-years.csv
- dft-road-casualty-statistics-casualty-last-5-years.csv

## Project Structure
- R/           → R scripts for EDA, modelling, preprocessing
- data/        → Raw datasets (not pushed to GitHub - see .gitignore)
- powerbi/     → Power BI dashboard file

## How to Run
1. Install R and RStudio
2. Download datasets from the URL above into /data folder
3. Open R/road_accident.R in RStudio
4. Run install.packages section first, then run full script
5. Output: accidents_cleaned.csv for Power BI

## R Packages Required
tidyverse, lubridate, corrplot, randomForest, caret, scales, viridis,
RColorBrewer, gridExtra

## Model Used
Random Forest Classifier — predicts accident severity
Metrics: Accuracy, F1-Score, Precision, Recall, Confusion Matrix