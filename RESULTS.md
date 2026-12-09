# Results and Evaluation

The final R script calculates model metrics each time it runs and saves them to:

`outputs/healthcare_model_comparison.csv`

It also saves the test-set predictions to:

`outputs/healthcare_model_predictions.csv`

The exact metrics are intentionally not hard-coded in this document because the final script uses its own synthetic-data generation workflow. Run the script in RStudio to produce the current outputs.

## Models

- **Logistic Regression** — supervised binary classification of the synthetic `ReadmissionStatus` label.
- **Decision Tree** — supervised binary classification of the same label.
- **K-Means** — unsupervised grouping of numeric healthcare-style measurements; cluster numbers are not medical diagnoses.

## Evaluation Measures

The classification comparison includes:

- Confusion matrix
- Accuracy
- Precision
- Recall
- F1-score

Accuracy should not be interpreted alone. Review precision, recall, F1-score, and the confusion matrices to understand how each model handles both classes.

## Limitations

- All records and labels are synthetic.
- The generated labels are not real patient outcomes.
- Metrics can vary with the generated data and should be treated as an educational demonstration.
- The current script imputes missing numerical values before splitting into training and test sets, which can introduce data leakage.
- Neither classification model nor the K-Means clusters are validated for healthcare decisions.
