# Healthcare Data Quality and Machine Learning

An educational R project demonstrating a complete workflow for healthcare-style data: synthetic data generation, data exploration, data cleaning, descriptive statistics, preprocessing, transformation, visualization, supervised classification, and unsupervised clustering.

> **Dataset and safety notice:** This project generates synthetic data by default. It does not contain real patient records and is not a medical tool. Its outputs must not be used for diagnosis, treatment, or real-world readmission decisions.

## Project Features

- Generates a reproducible synthetic dataset with a fixed random seed.
- Introduces common data-quality issues such as missing values, inconsistent readmission labels, invalid numerical values, and duplicate records.
- Explores dataset dimensions, sample records, summaries, and variable distributions.
- Calculates mean, median, mode, range, variance, and standard deviation.
- Removes duplicate rows, standardizes labels, handles invalid values, and imputes missing numerical values with medians.
- Creates Z-scores, a simple exploratory risk score, and age groups.
- Produces exploratory data visualizations.
- Trains and compares Logistic Regression and Decision Tree classifiers for readmission-status classification.
- Evaluates classification using confusion matrices, accuracy, precision, recall, and F1-score.
- Uses K-Means clustering and the elbow method to explore groups in the numeric measurements.
- Saves datasets, predictions, model comparison, and cluster summaries as CSV files.

## Dataset

The default script generates 300 synthetic records and appends 5 duplicate rows for data-cleaning practice. It includes these columns:

| Variable | Description |
|---|---|
| PatientID | Record identifier |
| Age | Patient age |
| Gender | Gender category |
| BloodPressure | Simulated blood-pressure value |
| CholesterolLevel | Simulated cholesterol value |
| HospitalStayDays | Simulated hospital stay duration |
| ReadmissionStatus | Simulated Yes/No outcome, with deliberately inconsistent labels |
| Diagnosis | Simulated diagnosis category |

The generator deliberately adds missing values, invalid numeric entries, inconsistent labels, and duplicate records so the cleaning workflow can be demonstrated.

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
- R packages: `dplyr` and `rpart`

Install packages if needed:

```r
install.packages("dplyr")
install.packages("rpart")
```

## How to Run

1. Clone or download this repository.
2. Open RStudio.
3. Set the working directory to the repository folder.
4. Open and run `R/healthcare_data_quality_analysis.R`.
5. The script generates its own synthetic dataset by default because `USE_OWN_DATA <- FALSE`.
6. Review the Console output and Plots pane.
7. Open the `outputs/` folder to inspect the generated CSV files.

### Using an existing CSV dataset

The script contains a `USE_OWN_DATA` setting near the top. It is set to `FALSE` by default. If you intentionally want to load your own compatible `healthcare_data.csv`, change it to `TRUE` and run the script again. The CSV must contain the eight columns listed above.

The separate `generate_synthetic_healthcare_data.R` file is retained as an additional dataset-generation exercise; it is not required for the default run of the main analysis script.

## Output Files

The main script creates an `outputs/` directory and saves:

- `healthcare_data_raw.csv` — generated raw dataset.
- `healthcare_cleaned_data.csv` — cleaned and preprocessed records.
- `healthcare_model_comparison.csv` — classification metrics for both models.
- `healthcare_model_predictions.csv` — actual and predicted test labels.
- `healthcare_kmeans_clusters.csv` — patient rows with cluster assignments.
- `healthcare_kmeans_cluster_summary.csv` — summary of measurements by cluster.

It also saves `healthcare_transformed_data.csv` in the working directory.

## Methodology and Limitations

- The dataset is synthetic and generated for learning purposes.
- The simulated readmission outcome is generated from a formula and should not be interpreted as a real clinical relationship.
- Median imputation is performed before the train-test split in this version. This can cause data leakage because information from the full dataset influences preprocessing. A future improvement is to estimate imputation values using training data only, then apply them to the test data.
- The chosen K-Means cluster labels are algorithmic groupings, not medical diagnoses.
- Model performance on synthetic data does not establish clinical validity or real-world predictive ability.

## Results

The script calculates metrics and writes them to `outputs/healthcare_model_comparison.csv` each time it runs. See [RESULTS.md](RESULTS.md) for notes about interpreting these outputs.

## Future Improvements

- Move imputation and other learned preprocessing steps inside the training-only workflow.
- Add cross-validation and more robust evaluation.
- Save plots as image files for easier portfolio review.
- Add a reproducible project environment and automated checks.
