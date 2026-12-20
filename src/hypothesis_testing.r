# hypothesis testing
# alpha = 0.05: if p-value < 0.05 we reject H0

dir.create("figures", showWarnings = FALSE)
png("figures/hyp_%02d.png", width = 1100, height = 650, res = 110)

# load cleaned data
df <- readRDS("data/cleaned_data.rds")

# same target order and colors as the EDA
df$target <- factor(df$target, levels = c("Dropout", "Enrolled", "Graduate"))
cols <- c("tomato", "gold", "steelblue")



# ---------------- Test 1: Chi-square test ----------------
# question: is getting a scholarship related to the student's final status?
# H0: scholarship and target are independent (no relation)
# H1: scholarship and target are related

schol_tab <- table(df$target, df$scholarship_holder)
colnames(schol_tab) <- c("No", "Yes")
schol_tab

# percentages inside each group to see the difference
round(prop.table(schol_tab, margin = 2) * 100, 1)

chisq.test(schol_tab)

# p-value < 0.05 -> reject H0
# scholarship and final status are related (76% of scholarship holders graduate vs 41% of others)

barplot(prop.table(schol_tab, margin = 2) * 100, beside = T, col = cols, ylim = c(0, 100),
        xlab = "Scholarship Holder", ylab = "Percentage (%)", main = "Outcome by Scholarship",
        legend = T, args.legend = list(x = "topleft", bty = "n"))



# ---------------- Test 2: t-test ----------------
# question: do graduates have a higher admission grade than dropouts?
# H0: mean grade of graduates = mean grade of dropouts
# H1: mean grade of graduates > mean grade of dropouts

grad <- df$admission_grade[df$target == "Graduate"]
drop <- df$admission_grade[df$target == "Dropout"]

mean(grad)
mean(drop)

t.test(grad, drop, alternative = "greater")

# p-value < 0.05 -> reject H0
# graduates had a higher admission grade on average (12.88 vs 12.50)

boxplot(grad, drop, names = c("Graduate", "Dropout"), col = c("steelblue", "tomato"),
        main = "Admission Grade: Graduate vs Dropout", ylab = "Grade (0 - 20)")



dev.off()
