# ============================================================
# PROJECT: Healthcare Data Quality and Statistics
# ============================================================
USE_OWN_DATA <- FALSE
library(dplyr)
library(rpart)
dir.create("outputs", showWarnings = FALSE)

# 1. DATA GENERATION / LOADING
generate_healthcare_data <- function(n = 300, seed = 42) {
  set.seed(seed)
  PatientID <- 1:n
  Age <- round(runif(n, 18, 90))
  Gender <- sample(c("Male", "Female"), n, replace = TRUE)
  BloodPressure <- round(rnorm(n, mean = 130, sd = 20))
  CholesterolLevel <- round(rnorm(n, mean = 200, sd = 40))
  HospitalStayDays <- round(rexp(n, rate = 1 / 4)) + 1
  Diagnosis <- sample(
    c("Diabetes", "Hypertension", "Heart Disease", "Asthma", "Other"),
    n, replace = TRUE
  )
  
  linear_pred <- -4.9 +
    0.018 * Age +
    0.012 * BloodPressure +
    0.009 * CholesterolLevel +
    0.06 * HospitalStayDays
  prob_readmit <- 1 / (1 + exp(-linear_pred))
  ReadmissionStatus <- ifelse(runif(n) < prob_readmit, "Yes", "No")
  
  df <- data.frame(
    PatientID, Age, Gender, BloodPressure, CholesterolLevel,
    HospitalStayDays, ReadmissionStatus, Diagnosis,
    stringsAsFactors = FALSE
  )
  
  messy_idx <- sample(seq_len(n), size = round(0.15 * n))
  replacements <- c("Y", "N", "1", "0", "yes", "no")
  df$ReadmissionStatus[messy_idx] <- sample(replacements, length(messy_idx), replace = TRUE)
  df$ReadmissionStatus[messy_idx] <- ifelse(
    df$ReadmissionStatus[messy_idx] %in% c("Y", "1", "yes"),
    sample(c("Y", "1", "yes"), length(messy_idx), replace = TRUE),
    sample(c("N", "0", "no"), length(messy_idx), replace = TRUE)
  )
  
  set_na <- function(col, frac = 0.05) {
    idx <- sample(seq_len(n), size = round(frac * n))
    col[idx] <- NA
    col
  }
  df$Age <- set_na(df$Age)
  df$BloodPressure <- set_na(df$BloodPressure)
  df$CholesterolLevel <- set_na(df$CholesterolLevel)
  df$HospitalStayDays <- set_na(df$HospitalStayDays)
  df$Gender <- set_na(df$Gender, 0.03)
  df$Diagnosis <- set_na(df$Diagnosis, 0.03)
  
  bad_idx <- sample(seq_len(n), 4)
  df$Age[bad_idx[1]] <- -5
  df$BloodPressure[bad_idx[2]] <- 999
  df$CholesterolLevel[bad_idx[3]] <- 5
  df$HospitalStayDays[bad_idx[4]] <- -2
  
  dup_rows <- df[sample(seq_len(n), 5), ]
  rbind(df, dup_rows)
}

if (USE_OWN_DATA) {
  data_path <- if (file.exists("healthcare_data.csv")) {
    "healthcare_data.csv"
  } else if (interactive()) {
    file.choose()
  } else {
    stop("Dataset file not found: healthcare_data.csv")
  }
  healthcare_df <- read.csv(data_path, stringsAsFactors = FALSE)
} else {
  healthcare_df <- generate_healthcare_data(n = 300, seed = 42)
  write.csv(healthcare_df, "outputs/healthcare_data_raw.csv", row.names = FALSE)
}

required_columns <- c(
  "PatientID", "Age", "Gender", "BloodPressure",
  "CholesterolLevel", "HospitalStayDays",
  "ReadmissionStatus", "Diagnosis"
)
missing_columns <- setdiff(required_columns, names(healthcare_df))
if (length(missing_columns) > 0) {
  stop(paste("Missing columns:", paste(missing_columns, collapse = ", ")))
}

numeric_columns <- c("PatientID", "Age", "BloodPressure", "CholesterolLevel", "HospitalStayDays")
healthcare_df[numeric_columns] <- lapply(
  healthcare_df[numeric_columns],
  function(x) as.numeric(as.character(x))
)

# 2. EXPLORATION 
print(dim(healthcare_df))
print(head(healthcare_df))
print(summary(healthcare_df))

get_mode <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_real_)
  values <- unique(x)
  values[which.max(tabulate(match(x, values)))]
}

# 3. DESCRIPTIVE STATISTICS
desc_stats <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(c(Mean = NA_real_, Median = NA_real_, Mode = NA_real_,
             Range = NA_real_, Variance = NA_real_, SD = NA_real_))
  }
  c(
    Mean = mean(x), Median = median(x), Mode = get_mode(x),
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
print(round(sapply(numerical_data, desc_stats), 2))

# 4. DATA CLEANING
# Step 1: Duplicate records remove karna
healthcare_clean <- distinct(healthcare_df)
# Step 2: ReadmissionStatus ke labels standardize karna
status_text <- toupper(
  trimws(as.character(healthcare_clean$ReadmissionStatus))
)

healthcare_clean$ReadmissionStatus <- case_when(
  is.na(status_text) | status_text == "" ~ "Unknown",
  status_text %in% c("Y", "YES", "1") ~ "Yes",
  status_text %in% c("N", "NO", "0") ~ "No",
  TRUE ~ "Unknown"
)
# Step 3: Gender aur Diagnosis ki extra spaces remove karna
healthcare_clean$Gender <- trimws(
  as.character(healthcare_clean$Gender)
)

healthcare_clean$Diagnosis <- trimws(
  as.character(healthcare_clean$Diagnosis)
)
# Step 4: Gender aur Diagnosis ki missing values ko Unknown banana
healthcare_clean$Gender[
  is.na(healthcare_clean$Gender) |
    healthcare_clean$Gender == ""
] <- "Unknown"

healthcare_clean$Diagnosis[
  is.na(healthcare_clean$Diagnosis) |
    healthcare_clean$Diagnosis == ""
] <- "Unknown"
# Step 5: Invalid numerical values ko NA banana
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
# Step 6: Cleaning results check karna
cat("Data dimensions after removing duplicates:\n")
print(dim(healthcare_clean))
cat("\nMissing values after cleaning:\n")
print(colSums(is.na(healthcare_clean)))
cat("\nReadmission Status:\n")
print(table(healthcare_clean$ReadmissionStatus))

# 5. DATA PREPROCESSING
# Step 1: Median imputation function banana
impute_median <- function(x) {
  if (all(is.na(x))) return(x)
  x[is.na(x)] <- median(x, na.rm = TRUE)
  return(x)
}
# Step 2: Numerical columns ki missing values fill karna
healthcare_clean <- healthcare_clean %>%
  mutate(
    Age = impute_median(Age),
    BloodPressure = impute_median(BloodPressure),
    CholesterolLevel = impute_median(CholesterolLevel),
    HospitalStayDays = impute_median(HospitalStayDays)
  )
# Step 3: Categorical variables ko factors mein convert karna
healthcare_clean$Gender <- factor(
  healthcare_clean$Gender
)
healthcare_clean$Diagnosis <- factor(
  healthcare_clean$Diagnosis
)
healthcare_clean$ReadmissionStatus <- factor(
  healthcare_clean$ReadmissionStatus,
  levels = c("No", "Yes", "Unknown")
)
# Step 4: Preprocessing results check karna
cat("Missing values after preprocessing:\n")
print(colSums(is.na(healthcare_clean)))
cat("\nGender categories:\n")
print(table(healthcare_clean$Gender))
cat("\nDiagnosis categories:\n")
print(table(healthcare_clean$Diagnosis))
cat("\nReadmission Status categories:\n")
print(table(healthcare_clean$ReadmissionStatus))

# 6. DATA TRANSFORMATION
# Step 1: Safe Z-score function banana
safe_zscore <- function(x) {
  # Check karna ke column mein valid values hain ya nahi
  if (
    all(is.na(x)) ||
    length(na.omit(x)) < 2 ||
    sd(x, na.rm = TRUE) == 0
  ) {
    return(rep(NA_real_, length(x)))
  }
  # Z-score calculate karna
  return(as.numeric(scale(x)))
}
# Step 2: New transformed dataset banana
healthcare_transformed <- healthcare_clean %>%
  mutate(
    # Blood Pressure ka Z-score
    BP_z = safe_zscore(BloodPressure),
    # Cholesterol ka Z-score
    Chol_z = safe_zscore(CholesterolLevel),
    # Dono Z-scores ka average Risk Score
    RiskScore = round((BP_z + Chol_z) / 2, 3),
    # Age ke basis par patients ko groups mein divide karna
    AgeGroup = factor(
      case_when(
        Age < 35 ~ "Young Adult",
        Age >= 35 & Age < 60 ~ "Middle-Aged",
        Age >= 60 ~ "Senior",
        TRUE ~ NA_character_
      ),
      # Age groups ka order set karna
      levels = c(
        "Young Adult",
        "Middle-Aged",
        "Senior"
      )
    )
  )
# Step 3: Transformed data display karna
cat("Transformed Dataset:\n")
print(head(healthcare_transformed))
cat("\nAge Groups:\n")
print(table(healthcare_transformed$AgeGroup))
cat("\nRisk Score Summary:\n")
print(summary(healthcare_transformed$RiskScore))
# Step 4: Transformed dataset CSV mein save karna
write.csv(
  healthcare_transformed,
  "healthcare_transformed_data.csv",
  row.names = FALSE
)
cat("\nTransformed dataset saved successfully!\n")

# 7. DATA VISUALIZATION
# Plot 1: Age distribution
hist(
  healthcare_transformed$Age,
  main = "Distribution of Patient Ages",
  xlab = "Age (Years)", ylab = "Frequency",
  col = "lightblue", border = "black"
)
# Plot 2: Age versus hospital stay
plot(
  healthcare_transformed$Age, healthcare_transformed$HospitalStayDays,
  main = "Patient Age vs. Hospital Stay Duration",
  xlab = "Age (Years)", ylab = "Hospital Stay (Days)",
  col = "darkred", pch = 19
)
# Plot 3: Cholesterol by readmission status
boxplot(
  CholesterolLevel ~ ReadmissionStatus, data = healthcare_transformed,
  main = "Cholesterol Levels by Readmission Status",
  xlab = "Readmission Status", ylab = "Cholesterol Level",
  col = "orange"
)
# Plot 4: Number of patients by diagnosis
par(mar = c(8, 4, 4, 2) + 0.1)
barplot(
  table(healthcare_transformed$Diagnosis),
  main = "Number of Patients by Diagnosis",
  ylab = "Number of Patients",
  col = "lightgreen", las = 2
)
mtext("Diagnosis", side = 1, line = 6.5)
par(mar = c(5, 4, 4, 2) + 0.1)

# 8. MACHINE LEARNING MODELS
ml_data <- healthcare_clean %>%
  filter(ReadmissionStatus %in% c("No", "Yes")) %>%
  select(Age, Gender, BloodPressure, CholesterolLevel,
         HospitalStayDays, Diagnosis, ReadmissionStatus) %>%
  droplevels() %>%
  na.omit()
ml_data$ReadmissionStatus <- factor(ml_data$ReadmissionStatus, levels = c("No", "Yes"))

set.seed(123)
no_rows <- which(ml_data$ReadmissionStatus == "No")
yes_rows <- which(ml_data$ReadmissionStatus == "Yes")
train_rows <- sort(c(
  sample(no_rows, size = floor(0.80 * length(no_rows))),
  sample(yes_rows, size = floor(0.80 * length(yes_rows)))
))
test_rows <- setdiff(seq_len(nrow(ml_data)), train_rows)

train_data <- ml_data[train_rows, ]
test_data <- ml_data[test_rows, ]

cat("\nTrain rows:", nrow(train_data), "| Test rows:", nrow(test_data), "\n")
print(table(train_data$ReadmissionStatus))
print(table(test_data$ReadmissionStatus))

logistic_model <- glm(
  ReadmissionStatus ~ Age + Gender + BloodPressure +
    CholesterolLevel + HospitalStayDays + Diagnosis,
  data = train_data, family = binomial
)
logistic_probs <- predict(logistic_model, newdata = test_data, type = "response")
logistic_preds <- factor(ifelse(logistic_probs >= 0.5, "Yes", "No"), levels = c("No", "Yes"))
print(summary(logistic_model))

decision_tree_model <- rpart(
  ReadmissionStatus ~ Age + Gender + BloodPressure +
    CholesterolLevel + HospitalStayDays + Diagnosis,
  data = train_data, method = "class",
  control = rpart.control(minsplit = 10, cp = 0.01)
)
tree_preds <- factor(
  as.character(predict(decision_tree_model, newdata = test_data, type = "class")),
  levels = c("No", "Yes")
)

calculate_metrics <- function(actual, predicted) {
  actual <- factor(actual, levels = c("No", "Yes"))
  predicted <- factor(predicted, levels = c("No", "Yes"))
  cm <- table(Actual = actual, Predicted = predicted)
  
  tn <- cm["No", "No"]
  fp <- cm["No", "Yes"]
  fn <- cm["Yes", "No"]
  tp <- cm["Yes", "Yes"]
  
  accuracy <- (tp + tn) / sum(cm)
  precision <- if ((tp + fp) == 0) 0 else tp / (tp + fp)
  recall <- if ((tp + fn) == 0) 0 else tp / (tp + fn)
  f1 <- if ((precision + recall) == 0) 0 else 2 * precision * recall / (precision + recall)
  
  list(
    confusion_matrix = cm,
    metrics = c(Accuracy = accuracy, Precision = precision, Recall = recall, F1_Score = f1)
  )
}

logistic_results <- calculate_metrics(test_data$ReadmissionStatus, logistic_preds)
tree_results <- calculate_metrics(test_data$ReadmissionStatus, tree_preds)

cat("\nLogistic Regression Confusion Matrix:\n")
print(logistic_results$confusion_matrix)
cat("\nDecision Tree Confusion Matrix:\n")
print(tree_results$confusion_matrix)

comparison_table <- data.frame(
  Model = c("Logistic Regression", "Decision Tree"),
  Accuracy = c(logistic_results$metrics["Accuracy"], tree_results$metrics["Accuracy"]),
  Precision = c(logistic_results$metrics["Precision"], tree_results$metrics["Precision"]),
  Recall = c(logistic_results$metrics["Recall"], tree_results$metrics["Recall"]),
  F1_Score = c(logistic_results$metrics["F1_Score"], tree_results$metrics["F1_Score"])
)
comparison_table[, 2:5] <- round(comparison_table[, 2:5], 3)
print(comparison_table)

# 9. K-MEANS CLUSTERING (UNSUPERVISED MACHINE LEARNING)
# K-Means groups patients using numeric healthcare measurements.
# Scaling is important because the variables use different units.
clustering_data <- healthcare_clean %>%
  select(PatientID, Age, BloodPressure, CholesterolLevel, HospitalStayDays) %>%
  na.omit()

clustering_features <- clustering_data %>%
  select(Age, BloodPressure, CholesterolLevel, HospitalStayDays)
# Standardize the variables so that no single measurement dominates.
clustering_scaled <- scale(clustering_features)
# Elbow method: calculate within-cluster sum of squares for k = 1 to 10.
set.seed(123)
max_k <- min(10, nrow(clustering_scaled) - 1)
wss <- sapply(1:max_k, function(k) {
  kmeans(clustering_scaled, centers = k, nstart = 25)$tot.withinss
})

plot(
  1:max_k, wss,
  type = "b", pch = 19,
  main = "Elbow Method for K-Means Clustering",
  xlab = "Number of Clusters (K)",
  ylab = "Total Within-Cluster Sum of Squares"
)
# Three clusters are used to create three patient groups.
# Cluster numbers are algorithmic labels, not medical diagnoses.
set.seed(123)
kmeans_model <- kmeans(clustering_scaled, centers = 3, nstart = 25)
clustering_results <- clustering_data
clustering_results$Cluster <- factor(kmeans_model$cluster)
cat("\nK-Means Cluster Sizes:\n")
print(kmeans_model$size)
cat("\nK-Means Cluster Centers (standardized values):\n")
print(round(kmeans_model$centers, 3))
# Summarize the original measurements for each cluster.
cluster_summary <- clustering_results %>%
  group_by(Cluster) %>%
  summarise(
    PatientCount = n(),
    AverageAge = round(mean(Age), 2),
    AverageBloodPressure = round(mean(BloodPressure), 2),
    AverageCholesterol = round(mean(CholesterolLevel), 2),
    AverageHospitalStay = round(mean(HospitalStayDays), 2),
    .groups = "drop"
  )

cat("\nK-Means Cluster Summary:\n")
print(cluster_summary)

# 10. ML PLOTS
metric_matrix <- as.matrix(comparison_table[, c("Accuracy", "Precision", "Recall", "F1_Score")])
rownames(metric_matrix) <- comparison_table$Model

barplot(
  t(metric_matrix),
  beside = TRUE,
  main = "Metrics Comparison of ML Models",
  xlab = "Models", ylab = "Score",
  ylim = c(0, 1.15), col = c("skyblue", "lightgreen", "salmon", "gold"),
  legend.text = c("Accuracy", "Precision", "Recall", "F1_Score"),
  args.legend = list(x = "topright", bty = "n", cex = 0.8)
)

plot(decision_tree_model, uniform = TRUE, main = "Decision Tree")
if (nrow(decision_tree_model$frame) > 1) {
  text(decision_tree_model, use.n = TRUE, all = TRUE, cex = 0.7)
}
# Visualize patient clusters using Blood Pressure and Cholesterol.
plot(
  clustering_scaled[, "BloodPressure"],
  clustering_scaled[, "CholesterolLevel"],
  col = as.integer(clustering_results$Cluster),
  pch = 19,
  main = "K-Means Patient Clusters",
  xlab = "Standardized Blood Pressure",
  ylab = "Standardized Cholesterol"
)
legend(
  "topright",
  legend = levels(clustering_results$Cluster),
  col = seq_along(levels(clustering_results$Cluster)),
  pch = 19,
  title = "Cluster"
)

# 11. SAVE CSV OUTPUTS
write.csv(healthcare_clean, "outputs/healthcare_cleaned_data.csv", row.names = FALSE)
write.csv(comparison_table, "outputs/healthcare_model_comparison.csv", row.names = FALSE)
write.csv(
  data.frame(
    Actual = test_data$ReadmissionStatus,
    Logistic_Regression = logistic_preds,
    Decision_Tree = tree_preds
  ),
  "outputs/healthcare_model_predictions.csv",
  row.names = FALSE
)
# Save K-Means patient assignments and cluster summary.
write.csv(clustering_results, "outputs/healthcare_kmeans_clusters.csv", row.names = FALSE)
write.csv(cluster_summary, "outputs/healthcare_kmeans_cluster_summary.csv", row.names = FALSE)
