# ============================================================
# PROJECT: Healthcare Data Quality and Statistics
# COURSE: Data Science Fundamentals
# PROGRAM: BS Data Science
# FINAL LAB PROJECT
#
# This file combines the original midterm analysis with the
# additional machine learning implementation required for
# the final project.
#
# Dataset: healthcare_data.csv
# Note: This is a small, synthetically generated teaching
# dataset. It must not be used for real medical decisions.
# ============================================================


# ------------------------------------------------------------
# 0. LOAD REQUIRED PACKAGE AND DATASET
# ------------------------------------------------------------

if (!requireNamespace("dplyr", quietly = TRUE)) {
  install.packages("dplyr")
}
library(dplyr)

if (!requireNamespace("rpart", quietly = TRUE)) {
  install.packages("rpart")
}
library(rpart)

cat("========================================\n")
cat("PROJECT: Healthcare Data Quality and Statistics\n")
cat("COURSE: Data Science Fundamentals\n")
cat("========================================\n")

cat("\nSelect the file healthcare_data.csv\n")
healthcare_df <- read.csv(
  file.choose(),
  stringsAsFactors = FALSE
)

# Required columns check
required_columns <- c(
  "PatientID", "Age", "Gender", "BloodPressure",
  "CholesterolLevel", "HospitalStayDays",
  "ReadmissionStatus", "Diagnosis"
)

missing_columns <- setdiff(required_columns, names(healthcare_df))
if (length(missing_columns) > 0) {
  stop(paste(
    "Missing columns:",
    paste(missing_columns, collapse = ", ")
  ))
}

# Convert numerical columns to numeric
numeric_columns <- c(
  "PatientID", "Age", "BloodPressure",
  "CholesterolLevel", "HospitalStayDays"
)

healthcare_df[numeric_columns] <- lapply(
  healthcare_df[numeric_columns],
  function(x) as.numeric(as.character(x))
)


# ------------------------------------------------------------
# 1. DATASET INFORMATION
# ------------------------------------------------------------

cat("\n========== DATASET INFORMATION ==========\n")
cat("Total Rows:", nrow(healthcare_df), "\n")
cat("Total Columns:", ncol(healthcare_df), "\n")

cat("\nDataset Dimensions:\n")
print(dim(healthcare_df))

cat("\nDataset Structure:\n")
str(healthcare_df)

cat("\nFirst Six Records:\n")
print(head(healthcare_df))

cat("\nDataset Summary:\n")
print(summary(healthcare_df))

variable_info <- data.frame(
  Variable = required_columns,
  Meaning = c(
    "Unique patient identification number",
    "Patient age in years",
    "Patient gender",
    "Recorded blood pressure value",
    "Recorded cholesterol level",
    "Number of hospital stay days",
    "Readmission status",
    "Patient recorded diagnosis"
  ),
  DataType = sapply(
    healthcare_df[required_columns],
    function(x) class(x)[1]
  )
)

cat("\nVariable Description:\n")
print(variable_info)


# ------------------------------------------------------------
# 2. DATA EXPLORATION
# ------------------------------------------------------------

cat("\n========== DATA EXPLORATION ==========\n")

cat("\nGender Frequency:\n")
print(table(healthcare_df$Gender, useNA = "ifany"))

cat("\nDiagnosis Frequency:\n")
print(table(healthcare_df$Diagnosis, useNA = "ifany"))

cat("\nReadmission Status Frequency:\n")
print(table(healthcare_df$ReadmissionStatus, useNA = "ifany"))

cat("\nAge Summary:\n")
print(summary(healthcare_df$Age))

cat("\nBlood Pressure Summary:\n")
print(summary(healthcare_df$BloodPressure))

cat("\nCholesterol Summary:\n")
print(summary(healthcare_df$CholesterolLevel))

cat("\nHospital Stay Summary:\n")
print(summary(healthcare_df$HospitalStayDays))


# ------------------------------------------------------------
# 3. DESCRIPTIVE STATISTICS
# ------------------------------------------------------------

get_mode <- function(x) {
  x <- x[!is.na(x)]

  if (length(x) == 0) {
    return(NA_real_)
  }

  values <- unique(x)
  values[which.max(tabulate(match(x, values)))]
}

desc_stats <- function(x) {
  x <- x[!is.na(x)]

  if (length(x) == 0) {
    return(c(
      Mean = NA_real_,
      Median = NA_real_,
      Mode = NA_real_,
      Range = NA_real_,
      Variance = NA_real_,
      SD = NA_real_
    ))
  }

  c(
    Mean = mean(x),
    Median = median(x),
    Mode = get_mode(x),
    Range = max(x) - min(x),
    Variance = if (length(x) > 1) var(x) else NA_real_,
    SD = if (length(x) > 1) sd(x) else NA_real_
  )
}

numerical_data <- list(
  Age = healthcare_df$Age,
  BloodPressure = healthcare_df$BloodPressure,
  CholesterolLevel = healthcare_df$CholesterolLevel,
  HospitalStayDays = healthcare_df$HospitalStayDays
)

cat("\n========== DESCRIPTIVE STATISTICS ==========\n")
raw_statistics <- round(sapply(numerical_data, desc_stats), 2)
print(raw_statistics)


# ------------------------------------------------------------
# 4. DATA CLEANING
# ------------------------------------------------------------

cat("\n========== DATA CLEANING ==========\n")

cat("\nMissing Values Before Cleaning:\n")
print(colSums(is.na(healthcare_df)))

cat("\nExact Duplicate Rows Found:\n")
print(sum(duplicated(healthcare_df)))

healthcare_clean <- distinct(healthcare_df)

cat("Rows Before Duplicate Removal:",
    nrow(healthcare_df), "\n")
cat("Rows After Duplicate Removal:",
    nrow(healthcare_clean), "\n")

# Standardize readmission labels
status_text <- toupper(
  trimws(as.character(healthcare_clean$ReadmissionStatus))
)

healthcare_clean$ReadmissionStatus <- case_when(
  is.na(status_text) | status_text == "" ~ "Unknown",
  status_text %in% c("Y", "YES", "1") ~ "Yes",
  status_text %in% c("N", "NO", "0") ~ "No",
  TRUE ~ "Unknown"
)

# Clean Gender and Diagnosis labels
healthcare_clean$Gender <- trimws(
  as.character(healthcare_clean$Gender)
)

healthcare_clean$Diagnosis <- trimws(
  as.character(healthcare_clean$Diagnosis)
)

healthcare_clean$Gender[
  is.na(healthcare_clean$Gender) |
    healthcare_clean$Gender == ""
] <- "Unknown"

healthcare_clean$Diagnosis[
  is.na(healthcare_clean$Diagnosis) |
    healthcare_clean$Diagnosis == ""
] <- "Unknown"

cat("\nReadmission Status After Standardization:\n")
print(table(healthcare_clean$ReadmissionStatus))

# Identify invalid values using the project's assumed ranges
healthcare_clean <- healthcare_clean %>%
  mutate(
    Age = ifelse(Age <= 0 | Age > 120, NA, Age),
    BloodPressure = ifelse(
      BloodPressure < 50 | BloodPressure > 250,
      NA, BloodPressure
    ),
    CholesterolLevel = ifelse(
      CholesterolLevel < 100 | CholesterolLevel > 400,
      NA, CholesterolLevel
    ),
    HospitalStayDays = ifelse(
      HospitalStayDays < 1,
      NA, HospitalStayDays
    )
  )

cat("\nMissing Values After Invalid-Value Check:\n")
print(colSums(is.na(healthcare_clean)))

# Fill missing numerical values with median
impute_median <- function(x) {
  if (all(is.na(x))) {
    return(x)
  }

  x[is.na(x)] <- median(x, na.rm = TRUE)
  x
}

healthcare_clean <- healthcare_clean %>%
  mutate(
    Age = impute_median(Age),
    BloodPressure = impute_median(BloodPressure),
    CholesterolLevel = impute_median(CholesterolLevel),
    HospitalStayDays = impute_median(HospitalStayDays)
  )

cat("\nMissing Values After Cleaning:\n")
print(colSums(is.na(healthcare_clean)))


# ------------------------------------------------------------
# 5. DATA PREPROCESSING
# ------------------------------------------------------------

healthcare_clean$Gender <- factor(healthcare_clean$Gender)
healthcare_clean$Diagnosis <- factor(healthcare_clean$Diagnosis)

healthcare_clean$ReadmissionStatus <- factor(
  healthcare_clean$ReadmissionStatus,
  levels = c("No", "Yes", "Unknown")
)

cat("\nData Types After Preprocessing:\n")
str(healthcare_clean)


# ------------------------------------------------------------
# 6. DATA TRANSFORMATION
# ------------------------------------------------------------

safe_zscore <- function(x) {
  if (all(is.na(x))) {
    return(x)
  }

  if (length(na.omit(x)) < 2 || sd(x, na.rm = TRUE) == 0) {
    return(rep(NA_real_, length(x)))
  }

  as.numeric(scale(x))
}

healthcare_transformed <- healthcare_clean %>%
  mutate(
    BP_z = safe_zscore(BloodPressure),
    Chol_z = safe_zscore(CholesterolLevel),
    RiskScore = round((BP_z + Chol_z) / 2, 3),
    AgeGroup = factor(
      case_when(
        Age < 35 ~ "Young Adult",
        Age >= 35 & Age < 60 ~ "Middle-Aged",
        Age >= 60 ~ "Senior",
        TRUE ~ NA_character_
      ),
      levels = c("Young Adult", "Middle-Aged", "Senior")
    )
  )

cat("\n========== TRANSFORMED DATA ==========\n")
print(head(healthcare_transformed))

cat("\nPatient Count by Age Group:\n")
print(table(healthcare_transformed$AgeGroup, useNA = "ifany"))


# ------------------------------------------------------------
# 7. MIDTERM DATA VISUALIZATION
# ------------------------------------------------------------

# Plot 1: Age distribution
hist(
  healthcare_transformed$Age,
  main = "Distribution of Patient Ages",
  xlab = "Age (Years)",
  ylab = "Frequency",
  col = "lightblue",
  border = "black"
)

# Plot 2: Age versus hospital stay
plot(
  healthcare_transformed$Age,
  healthcare_transformed$HospitalStayDays,
  main = "Patient Age vs. Hospital Stay Duration",
  xlab = "Age (Years)",
  ylab = "Hospital Stay (Days)",
  col = "darkred",
  pch = 19
)

# Plot 3: Cholesterol by readmission status
boxplot(
  CholesterolLevel ~ ReadmissionStatus,
  data = healthcare_transformed,
  main = "Cholesterol Levels by Readmission Status",
  xlab = "Readmission Status",
  ylab = "Cholesterol Level",
  col = "orange"
)

# Plot 4: Number of patients by diagnosis
barplot(
  table(healthcare_transformed$Diagnosis),
  main = "Number of Patients by Diagnosis",
  xlab = "Diagnosis",
  ylab = "Number of Patients",
  col = "lightgreen",
  las = 2
)


# ------------------------------------------------------------
# 8. MIDTERM PROJECT RESULTS
# ------------------------------------------------------------

cat("\n========== PROJECT RESULTS ==========\n")

cat("Original Rows:", nrow(healthcare_df), "\n")
cat("Rows After Duplicate Removal:",
    nrow(distinct(healthcare_df)), "\n")
cat("Final Cleaned Rows:", nrow(healthcare_clean), "\n")
cat("Columns in Cleaned Dataset:", ncol(healthcare_clean), "\n")

clean_numerical_data <- list(
  Age = healthcare_clean$Age,
  BloodPressure = healthcare_clean$BloodPressure,
  CholesterolLevel = healthcare_clean$CholesterolLevel,
  HospitalStayDays = healthcare_clean$HospitalStayDays
)

cat("\nDescriptive Statistics After Cleaning:\n")
clean_statistics <- round(sapply(clean_numerical_data, desc_stats), 2)
print(clean_statistics)

cat("\nFinal Gender Counts:\n")
print(table(healthcare_clean$Gender, useNA = "ifany"))

cat("\nFinal Diagnosis Counts:\n")
print(table(healthcare_clean$Diagnosis, useNA = "ifany"))

cat("\nFinal Readmission Status Counts:\n")
print(table(healthcare_clean$ReadmissionStatus, useNA = "ifany"))

cat("\nFinal Age Group Counts:\n")
print(table(healthcare_transformed$AgeGroup, useNA = "ifany"))

cat("\nAverage Patient Age:",
    round(mean(healthcare_clean$Age, na.rm = TRUE), 2), "\n")
cat("Average Blood Pressure:",
    round(mean(healthcare_clean$BloodPressure, na.rm = TRUE), 2), "\n")
cat("Average Cholesterol Level:",
    round(mean(healthcare_clean$CholesterolLevel, na.rm = TRUE), 2), "\n")
cat("Average Hospital Stay:",
    round(mean(healthcare_clean$HospitalStayDays, na.rm = TRUE), 2), "\n")


# ============================================================
# 9. FINAL PROJECT - INTRODUCTION TO MACHINE LEARNING
# ============================================================

cat("\n========================================\n")
cat("FINAL PROJECT - MACHINE LEARNING\n")
cat("========================================\n")

cat("\nMachine Learning Type: Supervised Learning\n")
cat("Problem Type: Binary Classification\n")
cat("Target Variable: ReadmissionStatus\n")
cat("Classes: No and Yes\n")

cat("\nObjective:\n")
cat("To investigate whether patient information can help classify\n")
cat("the readmission status as No or Yes.\n")

cat("\nImportant Dataset Limitation:\n")
cat("This dataset is synthetically generated for educational use.\n")
cat("The readmission labels were randomly assigned during dataset\n")
cat("generation. Therefore, strong predictive relationships may not\n")
cat("exist, and model results must be interpreted cautiously.\n")


# ============================================================
# 10. DATASET PREPARATION FOR MACHINE LEARNING
# ============================================================

# Keep only valid binary target classes
ml_data <- healthcare_clean %>%
  filter(ReadmissionStatus %in% c("No", "Yes")) %>%
  select(
    Age,
    Gender,
    BloodPressure,
    CholesterolLevel,
    HospitalStayDays,
    Diagnosis,
    ReadmissionStatus
  ) %>%
  droplevels()

# Remove incomplete records if any remain
ml_data <- na.omit(ml_data)

# Set target class order
ml_data$ReadmissionStatus <- factor(
  ml_data$ReadmissionStatus,
  levels = c("No", "Yes")
)

cat("\n========== MACHINE LEARNING DATA ==========\n")
cat("Rows available for ML:", nrow(ml_data), "\n")
cat("Input Features: Age, Gender, BloodPressure,")
cat(" CholesterolLevel, HospitalStayDays, Diagnosis\n")
cat("Target Variable: ReadmissionStatus\n")

cat("\nTarget Class Distribution:\n")
print(table(ml_data$ReadmissionStatus))

cat("\nPatientID is excluded because it is only a unique identifier.\n")
cat("BP_z, Chol_z and RiskScore are excluded to avoid unnecessary\n")
cat("duplicate representations of the original measurements.\n")

# Stratified 80 percent training and 20 percent testing split
set.seed(123)

no_rows <- which(ml_data$ReadmissionStatus == "No")
yes_rows <- which(ml_data$ReadmissionStatus == "Yes")

train_no <- sample(
  no_rows,
  size = floor(0.80 * length(no_rows))
)

train_yes <- sample(
  yes_rows,
  size = floor(0.80 * length(yes_rows))
)

train_rows <- sort(c(train_no, train_yes))
test_rows <- setdiff(seq_len(nrow(ml_data)), train_rows)

train_data <- ml_data[train_rows, ]
test_data <- ml_data[test_rows, ]

cat("\nTraining Rows:", nrow(train_data), "\n")
cat("Testing Rows:", nrow(test_data), "\n")

cat("\nTraining Class Distribution:\n")
print(table(train_data$ReadmissionStatus))

cat("\nTesting Class Distribution:\n")
print(table(test_data$ReadmissionStatus))

# Both classes must be present in training data
if (length(unique(train_data$ReadmissionStatus)) < 2) {
  stop("Training data must contain both No and Yes classes.")
}


# ============================================================
# 11. MODEL 1 - LOGISTIC REGRESSION
# ============================================================

cat("\n========== MODEL 1: LOGISTIC REGRESSION ==========\n")

cat("Logistic Regression is a classification algorithm.\n")
cat("It estimates the probability of a record belonging to a class.\n")
cat("It is used here to classify patient readmission status.\n")

logistic_model <- glm(
  ReadmissionStatus ~ Age + Gender + BloodPressure +
    CholesterolLevel + HospitalStayDays + Diagnosis,
  data = train_data,
  family = binomial
)

cat("\nLogistic Regression Model Summary:\n")
print(summary(logistic_model))

logistic_probabilities <- predict(
  logistic_model,
  newdata = test_data,
  type = "response"
)

logistic_predictions <- ifelse(
  logistic_probabilities >= 0.5,
  "Yes",
  "No"
)

logistic_predictions <- factor(
  logistic_predictions,
  levels = c("No", "Yes")
)

cat("\nLogistic Regression Predictions:\n")
print(data.frame(
  Actual = test_data$ReadmissionStatus,
  Predicted = logistic_predictions,
  Probability_Yes = round(logistic_probabilities, 3)
))


# ============================================================
# 12. MODEL 2 - DECISION TREE
# ============================================================

cat("\n========== MODEL 2: DECISION TREE ==========\n")

cat("A Decision Tree makes predictions using a sequence of\n")
cat("feature-based decision rules. It can model non-linear patterns\n")
cat("and is relatively easy to interpret.\n")

decision_tree_model <- rpart(
  ReadmissionStatus ~ Age + Gender + BloodPressure +
    CholesterolLevel + HospitalStayDays + Diagnosis,
  data = train_data,
  method = "class",
  control = rpart.control(
    minsplit = 10,
    cp = 0.01
  )
)

cat("\nDecision Tree Model:\n")
print(decision_tree_model)

tree_predictions <- predict(
  decision_tree_model,
  newdata = test_data,
  type = "class"
)

tree_predictions <- factor(
  as.character(tree_predictions),
  levels = c("No", "Yes")
)

cat("\nDecision Tree Predictions:\n")
print(data.frame(
  Actual = test_data$ReadmissionStatus,
  Predicted = tree_predictions
))


# ============================================================
# 13. MODEL EVALUATION
# ============================================================

# Function to calculate classification measures
calculate_metrics <- function(actual, predicted) {

  actual <- factor(actual, levels = c("No", "Yes"))
  predicted <- factor(predicted, levels = c("No", "Yes"))

  cm <- table(
    Actual = actual,
    Predicted = predicted
  )

  true_negative <- cm["No", "No"]
  false_positive <- cm["No", "Yes"]
  false_negative <- cm["Yes", "No"]
  true_positive <- cm["Yes", "Yes"]

  accuracy <- (true_positive + true_negative) / sum(cm)

  precision <- if ((true_positive + false_positive) == 0) {
    0
  } else {
    true_positive / (true_positive + false_positive)
  }

  recall <- if ((true_positive + false_negative) == 0) {
    0
  } else {
    true_positive / (true_positive + false_negative)
  }

  f1_score <- if ((precision + recall) == 0) {
    0
  } else {
    2 * precision * recall / (precision + recall)
  }

  list(
    confusion_matrix = cm,
    metrics = c(
      Accuracy = accuracy,
      Precision = precision,
      Recall = recall,
      F1_Score = f1_score
    )
  )
}

logistic_results <- calculate_metrics(
  test_data$ReadmissionStatus,
  logistic_predictions
)

tree_results <- calculate_metrics(
  test_data$ReadmissionStatus,
  tree_predictions
)

cat("\n========== LOGISTIC REGRESSION CONFUSION MATRIX ==========\n")
print(logistic_results$confusion_matrix)

cat("\n========== DECISION TREE CONFUSION MATRIX ==========\n")
print(tree_results$confusion_matrix)

comparison_table <- data.frame(
  Model = c("Logistic Regression", "Decision Tree"),
  Accuracy = c(
    logistic_results$metrics["Accuracy"],
    tree_results$metrics["Accuracy"]
  ),
  Precision = c(
    logistic_results$metrics["Precision"],
    tree_results$metrics["Precision"]
  ),
  Recall = c(
    logistic_results$metrics["Recall"],
    tree_results$metrics["Recall"]
  ),
  F1_Score = c(
    logistic_results$metrics["F1_Score"],
    tree_results$metrics["F1_Score"]
  )
)

comparison_table[, 2:5] <- round(comparison_table[, 2:5], 3)

cat("\n========== MODEL PERFORMANCE COMPARISON ==========\n")
print(comparison_table)


# ============================================================
# 14. MACHINE LEARNING VISUALIZATIONS
# ============================================================

# Visualization 1: Model accuracy comparison
accuracy_values <- c(
  logistic_results$metrics["Accuracy"],
  tree_results$metrics["Accuracy"]
)

barplot(
  accuracy_values,
  names.arg = c("Logistic Regression", "Decision Tree"),
  main = "Accuracy Comparison of ML Models",
  xlab = "Machine Learning Models",
  ylab = "Accuracy",
  ylim = c(0, 1),
  col = c("skyblue", "lightgreen"),
  las = 1
)

# Visualization 2: Logistic Regression confusion matrix
logistic_cm <- logistic_results$confusion_matrix

image(
  x = 1:2,
  y = 1:2,
  z = t(logistic_cm),
  axes = FALSE,
  col = heat.colors(20),
  main = "Logistic Regression Confusion Matrix",
  xlab = "Actual Class",
  ylab = "Predicted Class"
)

axis(1, at = 1:2, labels = c("No", "Yes"))
axis(2, at = 1:2, labels = c("No", "Yes"))
text(
  rep(1:2, each = 2),
  rep(1:2, times = 2),
  labels = as.vector(logistic_cm),
  cex = 1.4
)

# Visualization 3: Decision Tree
plot(
  decision_tree_model,
  uniform = TRUE,
  main = "Decision Tree for Readmission Classification"
)
text(
  decision_tree_model,
  use.n = TRUE,
  all = TRUE,
  cex = 0.7
)

# Visualization 4: Decision Tree confusion matrix
tree_cm <- tree_results$confusion_matrix

image(
  x = 1:2,
  y = 1:2,
  z = t(tree_cm),
  axes = FALSE,
  col = heat.colors(20),
  main = "Decision Tree Confusion Matrix",
  xlab = "Actual Class",
  ylab = "Predicted Class"
)

axis(1, at = 1:2, labels = c("No", "Yes"))
axis(2, at = 1:2, labels = c("No", "Yes"))
text(
  rep(1:2, each = 2),
  rep(1:2, times = 2),
  labels = as.vector(tree_cm),
  cex = 1.4
)


# ============================================================
# 15. RESULTS AND DISCUSSION
# ============================================================

cat("\n========== FINAL RESULTS AND DISCUSSION ==========\n")
print(comparison_table)

if (logistic_results$metrics["Accuracy"] >
    tree_results$metrics["Accuracy"]) {

  better_model <- "Logistic Regression"

} else if (tree_results$metrics["Accuracy"] >
           logistic_results$metrics["Accuracy"]) {

  better_model <- "Decision Tree"

} else {

  better_model <- "Both models have equal accuracy"
}

cat("\nModel with higher test accuracy:", better_model, "\n")

cat("\nInterpretation:\n")
cat("Accuracy represents the proportion of correct predictions.\n")
cat("Precision measures how many predicted Yes cases were correct.\n")
cat("Recall measures how many actual Yes cases were identified.\n")
cat("F1-Score combines precision and recall.\n")

cat("\nLimitations:\n")
cat("1. The dataset contains only a small number of patient records.\n")
cat("2. The dataset is synthetically generated for coursework.\n")
cat("3. Readmission labels were randomly generated, so meaningful\n")
cat("   predictive patterns may be weak or absent.\n")
cat("4. Results can change because of the small test set.\n")
cat("5. These models are educational examples, not clinical tools.\n")

cat("\nFuture Work:\n")
cat("A larger real-world approved dataset with clinically relevant\n")
cat("variables could be used to investigate readmission patterns.\n")
cat("Additional models and validation methods could also be tested.\n")


# ============================================================
# 16. SAVE FINAL OUTPUTS
# ============================================================

write.csv(
  healthcare_clean,
  "healthcare_cleaned_data.csv",
  row.names = FALSE
)

write.csv(
  comparison_table,
  "healthcare_model_comparison.csv",
  row.names = FALSE
)

prediction_output <- data.frame(
  Actual = test_data$ReadmissionStatus,
  Logistic_Regression = logistic_predictions,
  Decision_Tree = tree_predictions
)

write.csv(
  prediction_output,
  "healthcare_model_predictions.csv",
  row.names = FALSE
)

cat("\nFiles saved in the current working directory:\n")
cat("1. healthcare_cleaned_data.csv\n")
cat("2. healthcare_model_comparison.csv\n")
cat("3. healthcare_model_predictions.csv\n")

cat("\n========================================\n")
cat("COMPLETE HEALTHCARE FINAL PROJECT FINISHED\n")
cat("========================================\n")