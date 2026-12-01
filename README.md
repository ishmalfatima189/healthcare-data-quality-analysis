# Healthcare Data Quality and Statistics

An R-based data science project covering healthcare-style data exploration, cleaning, descriptive statistics, transformation, visualization, and introductory supervised machine learning.

> **Dataset notice:** The dataset is synthetically generated for educational use. It contains no real patient records and must not be used for diagnosis, treatment, readmission decisions, or any clinical purpose.

## Project Overview

The project uses a synthetic dataset with 123 rows (120 generated records plus 3 duplicate rows) and 8 columns. It explores common data quality issues and demonstrates a basic analysis workflow in R.

### Dataset fields

| Variable | Description |
|---|---|
| PatientID | Record identifier |
| Age | Patient age |
| Gender | Gender category |
| BloodPressure | Recorded blood pressure value |
| CholesterolLevel | Recorded cholesterol value |
| HospitalStayDays | Hospital stay duration |
| ReadmissionStatus | Yes/No label |
| Diagnosis | Diagnosis category |

## Workflow

1. Inspect dataset dimensions, structure, sample records, and summaries.
2. Explore categorical and numerical variables.
3. Calculate mean, median, mode, range, variance, and standard deviation.
4. Identify missing values, invalid values, inconsistent labels, and duplicate rows.
5. Remove exact duplicate rows and apply the project's cleaning rules.
6. Impute missing numerical values using medians.
7. Create standardized variables, a simple risk score, and age groups.
8. Generate exploratory plots.
9. Train and compare Logistic Regression and Decision Tree classifiers.
10. Evaluate models using confusion matrices, accuracy, precision, recall, and F1-score.

## Machine Learning

The classification target is `ReadmissionStatus`. The input features are Age, Gender, BloodPressure, CholesterolLevel, HospitalStayDays, and Diagnosis. PatientID is excluded because it is an identifier.

The script uses a stratified 80/20 train-test split with a fixed random seed. Two models are compared: Logistic Regression and Decision Tree.

See [RESULTS.md](RESULTS.md) for the recorded test metrics and their interpretation.

## Repository Structure

```text
healthcare-data-quality-analysis/
├── README.md
├── RESULTS.md
└── R/
    ├── healthcare_data_quality_analysis.R
    └── generate_synthetic_healthcare_data.R
```

## Requirements

- R
- R package: `dplyr`
- R package: `rpart`

The analysis script checks for these packages and offers to install them if they are missing.

## How to Run

1. Open RStudio.
2. Run `R/generate_synthetic_healthcare_data.R` to create `healthcare_data.csv` in the working directory.
3. Run `R/healthcare_data_quality_analysis.R`.
4. When prompted, select the generated `healthcare_data.csv` file.
5. Review the console output and plots. The script also writes cleaned data, model comparison, and prediction CSV files to the current working directory.

## Important Limitations

- The dataset is synthetic and small.
- Readmission labels are randomly generated; meaningful predictive relationships may not exist.
- The recorded test set contains only a small number of positive examples, so metrics are unstable.
- In this version, median imputation is performed before the train-test split. This can cause data leakage because information from the full dataset influences preprocessing. A future version should estimate imputation values on training data only and apply them to the test data.
- These models are coursework demonstrations, not validated medical prediction tools.

## Future Improvements

- Move preprocessing inside a training-only workflow to prevent leakage.
- Use cross-validation and more robust evaluation on a larger, appropriately licensed dataset.
- Add clearer visual summaries and compare additional baseline models.

## Author

BS Data Science student — COMSATS University Islamabad
