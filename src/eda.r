#hello world

dir.create("figures", showWarnings = FALSE)
png("figures/fig_%02d.png", width = 1100, height = 650, res = 110)

library(lattice)

# load cleaned data (works from project root or src folder)
df <- readRDS("data/cleaned_data.rds")


# quick look at the cleaned data
dim(df)
sum(is.na(df))
sum(duplicated(df))
names(df)
str(df)

# set target order and colors to keep all charts consistent
df$target <- factor(df$target, levels = c("Dropout", "Enrolled", "Graduate"))
cols <- c("tomato", "gold", "steelblue")

# 1. check target distribution first
t_counts <- table(df$target)
t_pct <- round(t_counts / sum(t_counts) * 100, 1)
t_counts
t_pct

par(mfrow = c(1, 2))
bp <- barplot(t_counts, col = cols, main = "Target Counts",
              xlab = "Status", ylab = "Students", ylim = c(0, 2600))
text(bp, t_counts + 100, labels = t_counts)

lbls <- paste(names(t_counts), t_pct)
lbls <- paste(lbls, "%", sep = "")
pie(t_counts, labels = lbls, col = cols, main = "Target Percentages")
par(mfrow = c(1, 1))

# 2. check distributions of main numeric columns to spot weird values or skewness
par(mfrow = c(2, 2))
hist(df$age_at_enrollment, prob = T, col = "lightblue",
     breaks = seq(15, 75, by = 2), xlab = "Age", main = "Age at Enrollment")
lines(density(df$age_at_enrollment), col = "blue", lwd = 2)

hist(df$admission_grade, prob = T, col = "lightgreen",
     breaks = seq(9, 20, by = 0.5), xlab = "Grade (0 - 20)", main = "Admission Grade")
lines(density(df$admission_grade), col = "darkgreen", lwd = 2)

hist(df$curricular_units_1st_sem_grade, col = "lightyellow",
     breaks = seq(0, 20, by = 1), xlab = "Grade (0 - 20)", main = "1st Sem Grade")

hist(df$curricular_units_2nd_sem_grade, col = "mistyrose",
     breaks = seq(0, 20, by = 1), xlab = "Grade (0 - 20)", main = "2nd Sem Grade")
par(mfrow = c(1, 1))


# 3. age is right-skewed so check outliers before deciding whether to drop them
par(mfrow = c(1, 2))
boxplot(df$age_at_enrollment, col = "lightblue", main = "Age Outliers", ylab = "Age")
rug(df$age_at_enrollment, side = 2)

boxplot(df$admission_grade, col = "lightgreen", main = "Admission Grade Outliers", ylab = "Grade (0 - 20)")
rug(df$admission_grade, side = 2)
par(mfrow = c(1, 1))



# count outliers using boxplot stats
length(boxplot.stats(df$age_at_enrollment)$out)
length(boxplot.stats(df$admission_grade)$out)



# check if older ages are errors or actually related to dropout (decision: keep them)
boxplot(age_at_enrollment ~ target, data = df, col = cols,
        main = "Age by Outcome", xlab = "Target", ylab = "Age")


print(densityplot(~ age_at_enrollment, group = target, data = df,
                  auto.key = T, lwd = 2, xlab = "Age",
                  main = "Age Density by Outcome"))



# 4. histograms showed a big spike at 0 in semester grades, check who gets 0
has_grade_s2 <- ifelse(df$curricular_units_2nd_sem_grade == 0, "Zero Grade", "Grade > 0")
zero_tab <- table(df$target, has_grade_s2)
zero_pct <- prop.table(zero_tab, margin = 2) * 100
round(zero_pct, 1)


barplot(zero_pct, beside = T, col = cols, ylim = c(0, 100),
        ylab = "Percentage (%)", main = "Outcome: Zero Grade vs Grade > 0 (2nd Sem)",
        legend = T, args.legend = list(x = "topright", bty = "n"))



# 0 grade is mostly dropouts, so keep 0s and also check grades for active students (> 0)
print(densityplot(~ curricular_units_2nd_sem_grade, group = target, data = df,
                  auto.key = T, lwd = 2, xlab = "2nd Sem Grade (0 - 20)",
                  main = "2nd Sem Grade Density (All Students)"))


active_s2 <- df[df$curricular_units_2nd_sem_grade > 0, ]
print(densityplot(~ curricular_units_2nd_sem_grade, group = target, data = active_s2,
                  auto.key = T, lwd = 2, xlab = "2nd Sem Grade (> 0)",
                  main = "2nd Sem Grade Density (Excluding 0s)"))


# 5. compare academic progress across 1st and 2nd semester
par(mfrow = c(2, 2))
boxplot(admission_grade ~ target, data = df, col = cols,
        main = "Admission Grade by Outcome", ylab = "Grade (0 - 20)")
boxplot(curricular_units_1st_sem_approved ~ target, data = df, col = cols,
        main = "1st Sem Approved Units", ylab = "Units")
boxplot(curricular_units_2nd_sem_approved ~ target, data = df, col = cols,
        main = "2nd Sem Approved Units", ylab = "Units")
boxplot(curricular_units_2nd_sem_grade ~ target, data = df, col = cols,
        main = "2nd Sem Grade by Outcome", ylab = "Grade (0 - 20)")
par(mfrow = c(1, 1))


# check average approved units per semester using aggregate
avg1 <- aggregate(df$curricular_units_1st_sem_approved, list(df$target), mean)
avg2 <- aggregate(df$curricular_units_2nd_sem_approved, list(df$target), mean)
avg_mat <- rbind(avg1$x, avg2$x)
rownames(avg_mat) <- c("1st Sem", "2nd Sem")
colnames(avg_mat) <- avg1$Group.1
round(avg_mat, 2)

bp2 <- barplot(avg_mat, beside = T, col = c("skyblue", "navy"), ylim = c(0, 8),
               ylab = "Average Approved Units", main = "Avg Approved Units: 1st vs 2nd Sem",
               legend = T, args.legend = list(x = "topleft", bty = "n"))
text(bp2, avg_mat + 0.3, labels = round(avg_mat, 2))


# check pass rate (approved / enrolled) for students enrolled in at least 1 unit
enr_s2 <- df[df$curricular_units_2nd_sem_enrolled > 0, ]
pass_rate <- enr_s2$curricular_units_2nd_sem_approved / enr_s2$curricular_units_2nd_sem_enrolled
aggregate(pass_rate, list(enr_s2$target), mean)

boxplot(pass_rate ~ enr_s2$target, col = cols,
        main = "2nd Sem Pass Rate (Approved / Enrolled)",
        xlab = "Target", ylab = "Pass Rate")


# check if 1st sem performance predicts 2nd sem performance
par(mfrow = c(1, 2))
plot(df$curricular_units_1st_sem_approved, df$curricular_units_2nd_sem_approved,
     col = cols[df$target], pch = 16, cex = 0.6,
     xlab = "1st Sem Approved", ylab = "2nd Sem Approved",
     main = "Approved Units: Sem 1 vs Sem 2")
legend("topleft", legend = levels(df$target), col = cols, pch = 16, bty = "n")

plot(df$curricular_units_1st_sem_grade, df$curricular_units_2nd_sem_grade,
     col = cols[df$target], pch = 16, cex = 0.6,
     xlab = "1st Sem Grade", ylab = "2nd Sem Grade",
     main = "Grades: Sem 1 vs Sem 2")
legend("topleft", legend = levels(df$target), col = cols, pch = 16, bty = "n")
par(mfrow = c(1, 1))


# 6. check if financial status explains dropout too
par(mfrow = c(1, 3))

tuition_tab <- table(df$target, df$tuition_fees_up_to_date)
colnames(tuition_tab) <- c("No", "Yes")
tuition_pct <- prop.table(tuition_tab, margin = 2) * 100
barplot(tuition_pct, beside = T, col = cols, ylim = c(0, 100),
        ylab = "Percentage (%)", main = "Tuition Fees Up to Date",
        legend = T, args.legend = list(x = "topright", bty = "n"))

schol_tab <- table(df$target, df$scholarship_holder)
colnames(schol_tab) <- c("No", "Yes")
schol_pct <- prop.table(schol_tab, margin = 2) * 100
barplot(schol_pct, beside = T, col = cols, ylim = c(0, 100),
        ylab = "Percentage (%)", main = "Scholarship Holder",
        legend = T, args.legend = list(x = "topright", bty = "n"))

debt_tab <- table(df$target, df$debtor)
colnames(debt_tab) <- c("No", "Yes")
debt_pct <- prop.table(debt_tab, margin = 2) * 100
barplot(debt_pct, beside = T, col = cols, ylim = c(0, 100),
        ylab = "Percentage (%)", main = "Debtor",
        legend = T, args.legend = list(x = "topright", bty = "n"))

par(mfrow = c(1, 1))


# check if unpaid tuition also connects to lower approved units
tuition_lbl <- ifelse(as.character(df$tuition_fees_up_to_date) == "1", "Up to Date", "Not Up to Date")
boxplot(df$curricular_units_2nd_sem_approved ~ tuition_lbl,
        col = c("tomato", "steelblue"),
        main = "2nd Sem Approved Units by Tuition Status",
        xlab = "Tuition Fees", ylab = "Approved Units")


# 7. check demographic factors (gender, attendance time, age groups)
age_grp <- cut(df$age_at_enrollment, breaks = c(16, 20, 25, 35, 75),
               labels = c("17-20", "21-25", "26-35", "36+"))

par(mfrow = c(1, 3))

gender_tab <- table(df$target, df$gender)
colnames(gender_tab) <- c("Female", "Male")
gender_pct <- prop.table(gender_tab, margin = 2) * 100
barplot(gender_pct, beside = T, col = cols, ylim = c(0, 80),
        ylab = "Percentage (%)", main = "Outcome by Gender",
        legend = T, args.legend = list(x = "topright", bty = "n"))

att_tab <- table(df$target, df$daytime_evening_attendance)
colnames(att_tab) <- c("Evening", "Daytime")
att_pct <- prop.table(att_tab, margin = 2) * 100
barplot(att_pct, beside = T, col = cols, ylim = c(0, 80),
        ylab = "Percentage (%)", main = "Attendance Mode",
        legend = T, args.legend = list(x = "topright", bty = "n"))

age_tab <- table(df$target, age_grp)
age_pct <- prop.table(age_tab, margin = 2) * 100
barplot(age_pct, beside = F, col = cols, ylim = c(0, 115),
        ylab = "Percentage (%)", xlab = "Age Group", main = "Outcome by Age Group",
        legend = T, args.legend = list(x = "top", horiz = T, bty = "n"))

par(mfrow = c(1, 1))


# 8. check dropout rate across courses (include sample size n so small courses stand out)
course_map <- c(
  "33" = "Biofuel Prod.", "171" = "Animation & Multimedia",
  "8014" = "Social Service (Eve)", "9003" = "Agronomy",
  "9070" = "Comm. Design", "9085" = "Vet Nursing",
  "9119" = "Informatics Eng.", "9130" = "Equinculture",
  "9147" = "Management", "9238" = "Social Service",
  "9254" = "Tourism", "9500" = "Nursing",
  "9556" = "Oral Hygiene", "9670" = "Advertising & Mktg",
  "9773" = "Journalism & Comm.", "9853" = "Basic Education",
  "9991" = "Management (Eve)"
)

c_name <- course_map[as.character(df$course)]
c_tab <- table(c_name, df$target)
c_total <- rowSums(c_tab)
c_drop <- round(c_tab[, "Dropout"] / c_total * 100, 1)
c_ord <- order(c_drop)
c_drop <- c_drop[c_ord]
c_lbls <- paste(names(c_drop), " (n=", c_total[names(c_drop)], ")", sep = "")



dotchart(c_drop, labels = c_lbls, cex = 0.8, pch = 19, color = "firebrick",
         xlim = c(0, 75), xlab = "Dropout Rate (%)",
         main = "Dropout Rate by Course")
         
abline(v = 32.1, col = "darkgray", lty = 2, lwd = 2)
text(34, 2, "Avg 32.1%", adj = 0, col = "darkgray", cex = 0.8)



# 9. check grouped parent occupations (shows why keeping missing and other mattered)
m_tab <- table(df$mothers_occupation, df$target)
m_total <- rowSums(m_tab)
m_drop <- round(m_tab[, "Dropout"] / m_total * 100, 1)
m_ord <- order(m_drop)
m_drop <- m_drop[m_ord]
m_lbls <- paste(names(m_drop), " (n=", m_total[names(m_drop)], ")", sep = "")


dotchart(m_drop, labels = m_lbls, cex = 0.8, pch = 19, color = "darkorange3",
         xlim = c(0, 85), xlab = "Dropout Rate (%)",
         main = "Dropout Rate by Mother's Occupation")
abline(v = 32.1, col = "darkgray", lty = 2, lwd = 2)
text(34, 2, "Avg 32.1%", adj = 0, col = "darkgray", cex = 0.8)



f_tab <- table(df$fathers_occupation, df$target)
f_total <- rowSums(f_tab)
f_drop <- round(f_tab[, "Dropout"] / f_total * 100, 1)
f_ord <- order(f_drop)
f_drop <- f_drop[f_ord]
f_lbls <- paste(names(f_drop), " (n=", f_total[names(f_drop)], ")", sep = "")



dotchart(f_drop, labels = f_lbls, cex = 0.8, pch = 19, color = "steelblue4",
         xlim = c(0, 85), xlab = "Dropout Rate (%)",
         main = "Dropout Rate by Father's Occupation")
abline(v = 32.1, col = "darkgray", lty = 2, lwd = 2)
text(34, 2, "Avg 32.1%", adj = 0, col = "darkgray", cex = 0.8)



# 10. check if macro economic columns separate outcomes (decision: very weak effect)
par(mfrow = c(1, 3))
boxplot(unemployment_rate ~ target, data = df, col = cols,
        main = "Unemployment Rate", ylab = "%")
boxplot(inflation_rate ~ target, data = df, col = cols,
        main = "Inflation Rate", ylab = "%")
boxplot(gdp ~ target, data = df, col = cols,
        main = "GDP", ylab = "GDP")
par(mfrow = c(1, 1))



# 11. check correlations among numeric features before modeling (watch for collinearity)
num_cols <- df[, c("age_at_enrollment", "previous_qualification_grade",
                   "admission_grade", "curricular_units_1st_sem_approved",
                   "curricular_units_2nd_sem_approved",
                   "curricular_units_2nd_sem_grade")]
colnames(num_cols) <- c("Age", "PrevGrade", "AdmGrade", "Sem1Appr", "Sem2Appr", "Sem2Grade")


round(cor(num_cols), 2)


plot(num_cols, col = cols[df$target], pch = 16, cex = 0.4,
     main = "Pairwise Plot of Key Numeric Features")


dev.off()