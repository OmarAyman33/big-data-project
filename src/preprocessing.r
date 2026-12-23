df <- read.csv("data/data.csv", sep = ";", na.strings = c("", "NA"),
               stringsAsFactors = FALSE, check.names = FALSE,
               fileEncoding = "UTF-8-BOM")

head(df)
dim(df)
str(df)

# this dataset has the least user friendly column names ever
names(df) <- tolower(trimws(names(df))) # lowercase everything and trim whitespace
names(df) <- gsub("'", "", names(df)) # remove apostrophe's
names(df) <- gsub("[^a-z0-9]+", "_", names(df)) # remove any non-alphanumeric characters with underscores
names(df) <- gsub("^_|_$", "", names(df)) # remove trailing underscores
# also, for some reason nationality was written wrong
names(df)[names(df) == "nacionality"] <- "nationality"

# check how much data is missing (none)
sort(round(colMeans(is.na(df)) * 100, 1), decreasing = TRUE)

# dataset has no duplicate rows
sum(duplicated(df))

# although there are no explicit null values, 34 is used when a parent's qualification is unknown
# 3 and 40 represent bachelor's degrees, 4 and 43 represent master's degrees, while 5 and 44 represent doctorates
qualification_cols <- c("previous_qualification", "mothers_qualification",
                        "fathers_qualification")

for (col in qualification_cols) {
  df[,col] <- as.character(df[,col])
  df[df[,col] == "34",col] <- "Unknown"
  df[df[,col] == "3" | df[,col] == "40", col] <- "Degree"
  df[df[,col] == "4" | df[,col] == "43", col] <- "Masters"
  df[df[,col] == "5" | df[,col] == "44", col] <- "Doctorate"
}

# admission and previous qualification grades are out of 200, while semester grades are out of 20
# divide the first two by 10 so all grades are measured on the same scale
df$previous_qualification_grade <- df$previous_qualification_grade / 10
df$admission_grade <- df$admission_grade / 10

# check whether zero semester grades correspond to students who actually failed
# and are not missing values
table(df$curricular_units_1st_sem_grade == 0,
      df$curricular_units_1st_sem_approved == 0)

table(df$curricular_units_2nd_sem_grade == 0,
      df$curricular_units_2nd_sem_approved == 0)

# a student cannot pass more courses than they take (duh), so we check for that
sum(df$curricular_units_1st_sem_approved > df$curricular_units_1st_sem_enrolled)
sum(df$curricular_units_2nd_sem_approved > df$curricular_units_2nd_sem_enrolled)

# this data is annoyingly squeaky clean

# here we check whether the international column tells us the same thing as being non-Portuguese
table(df$nationality != 1, df$international)
# since nationality being != 1 is identical to international, we drop it as it is redundant
df$nationality <- NULL

# convert categorical features into factors

cat_cols <- c("marital_status", "application_mode", "course",
              "daytime_evening_attendance", "previous_qualification",
              "mothers_qualification", "fathers_qualification",
              "mothers_occupation", "fathers_occupation", "displaced",
              "educational_special_needs", "debtor", "tuition_fees_up_to_date",
              "gender", "scholarship_holder", "international","target")

for (col in cat_cols) {
  df[,col] <- factor(df[,col])
}

# the target contains three classes, so it should also be treated as a factor
df$target <- factor(df$target)

# now that the feature types are correct, inspect the numerical values for anything unusual
num_cols <-num_cols <- c("application_order","previous_qualification_grade",
  "admission_grade","age_at_enrollment",
  "curricular_units_1st_sem_credited", "curricular_units_1st_sem_enrolled",
  "curricular_units_1st_sem_evaluations", "curricular_units_1st_sem_approved",
  "curricular_units_1st_sem_grade", "curricular_units_1st_sem_without_evaluations",
  "curricular_units_2nd_sem_credited", "curricular_units_2nd_sem_enrolled",
  "curricular_units_2nd_sem_evaluations", "curricular_units_2nd_sem_approved",
  "curricular_units_2nd_sem_grade", "curricular_units_2nd_sem_without_evaluations",
  "unemployment_rate", "inflation_rate", "gdp"
)
summary(df[num_cols])

# finally, check how the students are distributed across the three target classes
table(df$target)

head(df)
str(df)
write.csv(df, "data/cleaned_data.csv", row.names = FALSE)
saveRDS(df, "data/cleaned_data.rds")


# Classification specific preprocessing

# Drop all 12 post-enrollment semester columns so only enrollment-time features remain
leak_cols <- grep("^curricular_units_(1st|2nd)_sem_", names(df), value = TRUE)
df_model <- df[, !(names(df) %in% leak_cols)]

# Check for rare course levels (< 10 rows) and group them into "Other" if any exist
course_counts <- table(df_model$course)
if (any(course_counts < 10)) {
  rare_courses <- names(course_counts[course_counts < 10])
  df_model$course <- as.character(df_model$course)
  df_model$course[df_model$course %in% rare_courses] <- "Other"
  df_model$course <- factor(df_model$course)
}

dim(df_model)
saveRDS(df_model, "data/classification_data.rds")