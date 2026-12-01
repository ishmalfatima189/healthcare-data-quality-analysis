set.seed(42)
df <- data.frame(
  PatientID = 1:120,
  Age = sample(c(sample(18:85, 115, replace=TRUE), 0, 150, NA, NA, NA), 120),
  Gender = sample(c("Male","Female"), 120, replace=TRUE),
  BloodPressure = sample(c(sample(90:180, 115, replace=TRUE), 300, 20, NA, NA, NA), 120),
  CholesterolLevel = sample(150:300, 120, replace=TRUE),
  HospitalStayDays = sample(c(sample(1:20, 115, replace=TRUE), 0, NA, NA, NA, NA), 120),
  ReadmissionStatus = sample(c("Yes","No"), 120, replace=TRUE, prob=c(0.3,0.7)),
  Diagnosis = sample(c("Diabetes","Hypertension","Heart Disease","Asthma"), 120, replace=TRUE)
)
df <- rbind(df, df[c(3,11,36),])
write.csv(df, "healthcare_data.csv", row.names=FALSE)