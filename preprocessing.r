df <- read.csv("data/data.csv", sep = ";", na.strings = c("", "NA"),
               stringsAsFactors = FALSE, check.names = FALSE)

head(df)
dim(df)
str(df)

# first, make the column names easier to work with and fix the spelling of nationality
names(df) <- tolower(trimws(names(df)))
names(df) <- gsub("'", "", names(df))
names(df) <- gsub("[^a-z0-9]+", "_", names(df))
names(df) <- gsub("_$", "", names(df))
names(df)[names(df) == "nacionality"] <- "nationality"

# check how much data is missing in each column before deciding how to handle it
na_pct <- sort(round(colMeans(is.na(df)) * 100, 1), decreasing = TRUE)
cat("\n% missing per column (top 10):\n")
print(head(na_pct, 10))

# also check if any rows appear more than once
sum(duplicated(df))

# although there are no explicit null values, 34 is used when a parent's qualification is unknown
# some qualification codes also refer to the same degree, so we group the equivalent ones together
# 4 and 43 represent master's degrees, while 5 and 44 represent doctorates
qualification_cols <- c("previous_qualification", "mothers_qualification",
                        "fathers_qualification")

for (col in qualification_cols) {
  df[[col]] <- as.character(df[[col]])
  df[[col]][df[[col]] == "34"] <- "Unknown"
  df[[col]][df[[col]] %in% c("4", "43")] <- "Masters"
  df[[col]][df[[col]] %in% c("5", "44")] <- "Doctorate"
}

# the parents' occupations are recorded at different levels of detail
# for example, teachers (123) and health professionals (122) both belong to group 2
# we group the detailed occupations into their broader categories since many occur very rarely
occupation_cols <- c("mothers_occupation", "fathers_occupation")

for (col in occupation_cols) {
  x <- df[[col]]
  cat("\n", col, "- missing occupation codes:", sum(x == 99), "\n")
  
  # armed forces occupations are an exception and belong to group 10
  x[x >= 100 & x < 110] <- 10
  x[x >= 110] <- (x[x >= 110] %/% 10) %% 10
  
  # code 99 means the occupation was not recorded, which is different from code 90 (other)
  df[[col]] <- factor(x, levels = c(0:10, 90, 99),
                      labels = c("Student", "Managers", "Professionals",
                                 "Technicians", "Administrative",
                                 "Service and sales", "Agriculture",
                                 "Skilled trades", "Machine operators",
                                 "Unskilled", "Armed forces",
                                 "Other", "Missing"))
}

# admission and previous qualification grades are out of 200, while semester grades are out of 20
# divide the first two by 10 so all grades are measured on the same scale
df$previous_qualification_grade <- df$previous_qualification_grade / 10
df$admission_grade <- df$admission_grade / 10

# check whether zero semester grades correspond to students who did not pass any units
# since this is the case in our data, we keep the zeros rather than treating them as missing
table(df$curricular_units_1st_sem_grade == 0,
      df$curricular_units_1st_sem_approved == 0)

table(df$curricular_units_2nd_sem_grade == 0,
      df$curricular_units_2nd_sem_approved == 0)

# a student cannot pass more units than they enrolled in, so check for such cases
sum(df$curricular_units_1st_sem_approved > df$curricular_units_1st_sem_enrolled)
sum(df$curricular_units_2nd_sem_approved > df$curricular_units_2nd_sem_enrolled)

# check whether the international column tells us the same thing as being non-Portuguese
table(df$nationality != 1, df$international)
# we could keep only international to reduce the number of rare categories
# for now, keep nationality so that we do not lose information about individual countries
# df$nationality <- NULL  # if enabled, also remove "nationality" from cat_cols

# many categorical features are stored as numbers even though the numbers are just labels
# convert them into factors so R does not interpret them as numerical measurements
cat_cols <- c("marital_status", "application_mode", "course",
              "daytime_evening_attendance", "previous_qualification",
              "nationality", "mothers_qualification", "fathers_qualification",
              "mothers_occupation", "fathers_occupation", "displaced",
              "educational_special_needs", "debtor", "tuition_fees_up_to_date",
              "gender", "scholarship_holder", "international")

for (col in cat_cols) {
  df[[col]] <- factor(df[[col]])
}

# the target contains three classes, so it should also be treated as a factor
df$target <- factor(df$target)

# now that the feature types are correct, inspect the numerical values for anything unusual
num_cols <- names(df)[sapply(df, is.numeric)]
summary(df[num_cols])

# finally, check how the students are distributed across the three target classes
table(df$target)

head(df)
str(df)
write.csv(df, "data/cleaned_data.csv", row.names = FALSE)