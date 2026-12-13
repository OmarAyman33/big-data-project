labels <- read.csv("data/training_set_labels.csv")
features <- read.csv("data/training_set_features.csv", na.strings = c("", "NA"), stringsAsFactors = FALSE)

head(labels)
head(features)

# merge label & feature data into one big dataframe
df <- merge(features, labels, by = "respondent_id")
dim(df)

# Inspect percentage of missing values in each feature
na_pct <- sort(round(colMeans(is.na(df)) * 100, 1), decreasing = TRUE)
cat("\n% missing per column (top 10):\n")
print(head(na_pct, 10))

# drop rows with too many missing values (10 values)
row_na <- rowSums(is.na(df))
df <- df[row_na < 10,]

unique(df$employment_status)

# not in labor force and unemployed mean the same thing
df$employment_status[df$employment_status == "Unemployed" | df$employment_status == "Not in Labor Force"] <- "Unemployed"

# unemployed workers' null values in employment occupation & industry are replaced by unemployed
df$employment_occupation[df$employment_status == "Unemployed" & is.na(df$employment_occupation)] <- "Unemployed" 
df$employment_industry[df$employment_status == "Unemployed" & is.na(df$employment_industry)] <- "Unemployed"

# preprocessing for categorical columns specifically:
cat_cols <- c("age_group", "education", "race", "sex", "income_poverty",
              "marital_status", "rent_or_own", "employment_status",
              "hhs_geo_region", "census_msa", "employment_industry",
              "employment_occupation", "health_insurance")

for(col in cat_cols) {
  df[[col]] <- as.character(df[[col]])
  df[[col]][is.na(df[[col]])] <- "missing"
  df[[col]] <- factor(df[[col]])
}

# median imputation for null values in numerical features
num_cols <- c("h1n1_concern", "h1n1_knowledge",
              "behavioral_antiviral_meds", "behavioral_avoidance",
              "behavioral_face_mask", "behavioral_wash_hands",
              "behavioral_large_gatherings", "behavioral_outside_home",
              "behavioral_touch_face",
              "doctor_recc_h1n1", "doctor_recc_seasonal",
              "chronic_med_condition", "child_under_6_months", "health_worker",
              "opinion_h1n1_vacc_effective", "opinion_h1n1_risk",
              "opinion_h1n1_sick_from_vacc",
              "opinion_seas_vacc_effective", "opinion_seas_risk",
              "opinion_seas_sick_from_vacc",
              "household_adults", "household_children")

for (col in num_cols) {
  df[[col]][is.na(df[[col]])] <- median(df[[col]], na.rm = TRUE)
}


head(df)
write.csv(df, "data/cleaned_data.csv", row.names = FALSE)
