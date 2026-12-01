# Model Results and Evaluation

This file records the output from the completed R project run. Results are specific to the synthetic dataset and the fixed train-test split used in that run.

## Experimental Setup

- Initial dataset: 123 rows and 8 columns.
- Duplicate rows removed: 3.
- Cleaned dataset: 120 records.
- Training set: 95 records.
- Test set: 25 records.
- Training class distribution: 71 No and 24 Yes.
- Test class distribution: 18 No and 7 Yes.
- Target: ReadmissionStatus.
- Models: Logistic Regression and Decision Tree.

## Confusion Matrices

Rows represent actual classes and columns represent predicted classes.

### Logistic Regression

| Actual / Predicted | No | Yes |
|---|---:|---:|
| No | 17 | 1 |
| Yes | 7 | 0 |

### Decision Tree

| Actual / Predicted | No | Yes |
|---|---:|---:|
| No | 16 | 2 |
| Yes | 6 | 1 |

## Performance Comparison

| Model | Accuracy | Precision | Recall | F1-score |
|---|---:|---:|---:|---:|
| Logistic Regression | 0.680 | 0.000 | 0.000 | 0.000 |
| Decision Tree | 0.680 | 0.333 | 0.143 | 0.200 |

## Interpretation

Both models recorded 68% accuracy on this test split. Logistic Regression did not identify any of the seven positive test cases. The Decision Tree identified one positive case, resulting in non-zero precision, recall, and F1-score.

Accuracy alone does not describe performance on the less frequent positive class. The confusion matrices and recall values show that both models performed poorly at identifying positive readmission cases.

## Limitations

- The dataset is synthetic; readmission labels were randomly assigned during data generation.
- The test set contains only seven positive cases, so one prediction can noticeably change the metrics.
- Results may vary with a different sample or split.
- The current script imputes missing numerical values before splitting the data. This creates a risk of data leakage. Future work should fit imputation values using only training data.
- These results are educational and must not be interpreted as evidence of clinical usefulness.
