
set.seed(42)

library(nnet)
library(ggplot2)

# Resolve paths whether run from project root or src/
if (file.exists("data/classification_data.rds")) {
  root_dir <- "."
} else if (file.exists("../data/classification_data.rds")) {
  root_dir <- ".."
} else {
  stop("Could not find data/classification_data.rds. Run src/preprocessing.r first.")
}

rds_path <- file.path(root_dir, "data", "classification_data.rds")
fig_dir  <- file.path(root_dir, "figures", "classification")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

df <- readRDS(rds_path)
cls_order <- c("Dropout", "Enrolled", "Graduate")

# Set "Graduate" as the reference class so Dropout coefficients compare
# directly against Graduate (Dropout vs. Graduate log-odds)
df$target <- relevel(factor(df$target, levels = cls_order), ref = "Graduate")

cat("Dataset dimensions:", nrow(df), "rows x", ncol(df), "columns\n")
cat("\nFull dataset target distribution:\n")
print(table(factor(df$target, levels = cls_order)))

# 80/20 training/test split
set.seed(42)
train_idx <- unlist(lapply(levels(df$target), function(cls) {
  idx <- which(df$target == cls)
  sample(idx, size = round(0.8 * length(idx)))
}))

train_data <- df[train_idx, ]
test_data  <- df[-train_idx, ]

cat("\nTrain size:", nrow(train_data), "| Test size:", nrow(test_data), "\n")
cat("Train class proportions (%):\n")
print(round(prop.table(table(factor(train_data$target, levels = cls_order))) * 100, 1))
cat("Test class proportions (%):\n")
print(round(prop.table(table(factor(test_data$target, levels = cls_order))) * 100, 1))

num_cols <- names(train_data)[sapply(train_data, is.numeric)]
train_means <- colMeans(train_data[, num_cols, drop = FALSE])
train_sds   <- apply(train_data[, num_cols, drop = FALSE], 2, sd)

train_data[, num_cols] <- scale(train_data[, num_cols, drop = FALSE],
                                center = train_means, scale = train_sds)
test_data[, num_cols]  <- scale(test_data[, num_cols, drop = FALSE],
                                center = train_means, scale = train_sds)

cat("\nStandardized numeric predictors (", length(num_cols), "):",
    paste(num_cols, collapse = ", "), "\n")

# multinomial logistic regression
model <- nnet::multinom(target ~ ., data = train_data, maxit = 500, trace = FALSE)
cat("\nModel converged:", model$convergence == 0,
    "(convergence code:", model$convergence, ")\n")

# evaluations
preds  <- predict(model, newdata = test_data)
actual <- factor(test_data$target, levels = cls_order)
pred_f <- factor(preds, levels = cls_order)

cm <- table(Actual = actual, Predicted = pred_f)
accuracy <- sum(diag(cm)) / sum(cm)

metrics_df <- data.frame(
  Class     = cls_order,
  Precision = numeric(length(cls_order)),
  Recall    = numeric(length(cls_order)),
  F1        = numeric(length(cls_order))
)

for (i in seq_along(cls_order)) {
  tp <- cm[i, i]
  fp <- sum(cm[, i]) - tp
  fn <- sum(cm[i, ]) - tp
  prec <- if ((tp + fp) > 0) tp / (tp + fp) else 0
  rec  <- if ((tp + fn) > 0) tp / (tp + fn) else 0
  f1   <- if ((prec + rec) > 0) 2 * prec * rec / (prec + rec) else 0
  metrics_df[i, c("Precision", "Recall", "F1")] <- c(prec, rec, f1)
}

macro_f1 <- mean(metrics_df$F1)

cat("\n================ TEST SET EVALUATION ================\n")
cat(sprintf("Overall Accuracy: %.2f%%\n\n", accuracy * 100))

cat("Confusion Matrix (Counts):\n")
print(cm)

cat("\nPer-Class Metrics:\n")
metrics_print <- metrics_df
metrics_print[, -1] <- round(metrics_print[, -1], 4)
print(metrics_print, row.names = FALSE)
cat(sprintf("\nMacro (Average) F1-Score: %.4f\n", macro_f1))
cat("=====================================================\n")


target_cols <- c("Dropout" = "tomato", "Enrolled" = "gold", "Graduate" = "steelblue")

# Plot 1: Class Distribution
dist_df <- as.data.frame(table(Class = factor(df$target, levels = cls_order)))
names(dist_df)[2] <- "Count"
dist_df$Pct <- dist_df$Count / sum(dist_df$Count) * 100
dist_df$Label <- sprintf("%d (%.1f%%)", dist_df$Count, dist_df$Pct)

p_dist <- ggplot(dist_df, aes(x = Class, y = Count, fill = Class)) +
  geom_col(width = 0.65, color = "gray30", linewidth = 0.3) +
  geom_text(aes(label = Label), vjust = -0.5, size = 4, fontface = "bold") +
  scale_fill_manual(values = target_cols) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(title = "Target Class Distribution (Full Dataset)",
       subtitle = sprintf("n = %d students across 3 academic outcome classes", nrow(df)),
       x = "Target Outcome", y = "Number of Students") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold"))

ggsave(file.path(fig_dir, "class_distribution.png"), p_dist,
       width = 7.5, height = 5, dpi = 150, bg = "white")

# Plot 2: Confusion Matrix Heatmap (counts & row percentages)
cm_df <- as.data.frame(cm)
cm_df$RowTotal <- ave(cm_df$Freq, cm_df$Actual, FUN = sum)
cm_df$RowPct <- cm_df$Freq / cm_df$RowTotal * 100
cm_df$Label <- sprintf("%d\n(%.1f%%)", cm_df$Freq, cm_df$RowPct)
cm_df$Actual <- factor(cm_df$Actual, levels = rev(cls_order))
cm_df$Predicted <- factor(cm_df$Predicted, levels = cls_order)
cm_df$TextCol <- ifelse(cm_df$RowPct > 52, "white", "gray15")

p_cm <- ggplot(cm_df, aes(x = Predicted, y = Actual, fill = RowPct)) +
  geom_tile(color = "white", linewidth = 1.2) +
  geom_text(aes(label = Label, color = TextCol), size = 4.5, fontface = "bold") +
  scale_fill_gradient(low = "#f0f5fa", high = "#1d4e89", limits = c(0, 100),
                      name = "Row %") +
  scale_color_identity() +
  labs(title = "Test-Set Confusion Matrix (Multinomial Logistic Regression)",
       subtitle = sprintf("Accuracy = %.1f%% | Macro F1 = %.3f | n_test = %d",
                          accuracy * 100, macro_f1, sum(cm)),
       x = "Predicted Class", y = "Actual Class") +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(),
        plot.title = element_text(face = "bold"))

ggsave(file.path(fig_dir, "confusion_matrix.png"), p_cm,
       width = 7.5, height = 5.5, dpi = 150, bg = "white")

# Plot 3: Per-Class Precision, Recall & F1-Score
metrics_long <- rbind(
  data.frame(Class = metrics_df$Class, Metric = "Precision", Score = metrics_df$Precision),
  data.frame(Class = metrics_df$Class, Metric = "Recall",    Score = metrics_df$Recall),
  data.frame(Class = metrics_df$Class, Metric = "F1-Score",  Score = metrics_df$F1)
)
metrics_long$Class <- factor(metrics_long$Class, levels = cls_order)
metrics_long$Metric <- factor(metrics_long$Metric, levels = c("Precision", "Recall", "F1-Score"))

p_f1 <- ggplot(metrics_long, aes(x = Class, y = Score, fill = Metric)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65,
           color = "gray30", linewidth = 0.25) +
  geom_text(aes(label = sprintf("%.2f", Score)),
            position = position_dodge(width = 0.72), vjust = -0.4, size = 3.5, fontface = "bold") +
  geom_hline(yintercept = macro_f1, linetype = "dashed", color = "firebrick", linewidth = 0.8) +
  annotate("label", x = 2, y = macro_f1 + 0.055,
           label = sprintf("Macro F1 = %.2f", macro_f1),
           hjust = 0.5, color = "firebrick", fill = "white",
           linewidth = 0.25, size = 3.6, fontface = "bold") +
  scale_fill_manual(values = c("Precision" = "#4e79a7", "Recall" = "#f28e2b", "F1-Score" = "#59a14f")) +
  scale_y_continuous(limits = c(0, 1.0), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Per-Class Precision, Recall & F1-Score (Test Set)",
       subtitle = "Macro F1 highlights performance on the minority Enrolled class",
       x = "Target Class", y = "Score (0 - 1)", fill = "") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold"))

ggsave(file.path(fig_dir, "per_class_f1.png"), p_f1,
       width = 8, height = 5.2, dpi = 150, bg = "white")

# Plot 4: Top 12 Standardized Coefficients (Dropout vs. Reference: Graduate)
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

clean_coef_name <- function(nm) {
  nm <- sub("^course([0-9]+)$", "COURSE_\\1", nm)
  if (grepl("^COURSE_", nm)) {
    code <- sub("^COURSE_", "", nm)
    return(paste0("Course: ", ifelse(code %in% names(course_map), course_map[code], code)))
  }
  nm <- gsub("^tuition_fees_up_to_date1$", "Tuition Fees Up-to-Date (Yes)", nm)
  nm <- gsub("^scholarship_holder1$", "Scholarship Holder (Yes)", nm)
  nm <- gsub("^debtor1$", "Debtor (Yes)", nm)
  nm <- gsub("^gender1$", "Gender (Male)", nm)
  nm <- gsub("^displaced1$", "Displaced (Yes)", nm)
  nm <- gsub("^international1$", "International (Yes)", nm)
  nm <- gsub("^educational_special_needs1$", "Special Ed. Needs (Yes)", nm)
  nm <- gsub("^daytime_evening_attendance1$", "Daytime Attendance (Yes)", nm)
  nm <- gsub("^mothers_occupation", "Mother Occ.: ", nm)
  nm <- gsub("^fathers_occupation", "Father Occ.: ", nm)
  nm <- gsub("^mothers_qualification", "Mother Qual.: ", nm)
  nm <- gsub("^fathers_qualification", "Father Qual.: ", nm)
  nm <- gsub("^previous_qualification_grade$", "Prev. Qual. Grade (z)", nm)
  nm <- gsub("^previous_qualification", "Prev. Qual.: ", nm)
  nm <- gsub("^application_mode", "App. Mode: ", nm)
  nm <- gsub("^application_order$", "Application Order (z)", nm)
  nm <- gsub("^marital_status", "Marital Status: ", nm)
  nm <- gsub("^admission_grade$", "Admission Grade (z)", nm)
  nm <- gsub("^age_at_enrollment$", "Age at Enrollment (z)", nm)
  nm <- gsub("^unemployment_rate$", "Unemployment Rate (z)", nm)
  nm <- gsub("^inflation_rate$", "Inflation Rate (z)", nm)
  nm <- gsub("^gdp$", "GDP (z)", nm)
  nm
}

drop_coefs <- coef(model)["Dropout", ]
drop_coefs <- drop_coefs[names(drop_coefs) != "(Intercept)"]

cat("\nTop 15 absolute coefficients for Dropout vs. Graduate:\n")
top_idx_15 <- order(abs(drop_coefs), decreasing = TRUE)[1:min(15, length(drop_coefs))]
print(round(drop_coefs[top_idx_15], 3))

top_n <- 12
top_idx <- order(abs(drop_coefs), decreasing = TRUE)[1:top_n]
coef_df <- data.frame(
  RawName = names(drop_coefs)[top_idx],
  Term    = sapply(names(drop_coefs)[top_idx], clean_coef_name, USE.NAMES = FALSE),
  Coef    = as.numeric(drop_coefs[top_idx])
)
coef_df$Direction <- ifelse(coef_df$Coef > 0, "Increases Dropout Risk (+)", "Reduces Dropout Risk (-)")
coef_df$Term <- factor(coef_df$Term, levels = rev(coef_df$Term))

x_pad <- max(abs(coef_df$Coef)) * 0.16

p_coef <- ggplot(coef_df, aes(x = Coef, y = Term, fill = Direction)) +
  geom_col(width = 0.7, color = "gray30", linewidth = 0.25) +
  geom_vline(xintercept = 0, color = "gray25", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%+.2f", Coef),
                hjust = ifelse(Coef >= 0, -0.15, 1.15)),
            size = 3.4, fontface = "bold") +
  scale_fill_manual(values = c("Increases Dropout Risk (+)" = "tomato",
                               "Reduces Dropout Risk (-)"   = "steelblue")) +
  scale_x_continuous(limits = c(min(coef_df$Coef) - x_pad, max(coef_df$Coef) + x_pad)) +
  labs(title = "Top 12 Predictors of Dropout vs. Graduate",
       subtitle = "Standardized log-odds coefficients from Multinomial Logistic Regression",
       x = "Coefficient (Dropout vs. Reference: Graduate)", y = "", fill = "") +
  theme_minimal(base_size = 11.5) +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold"))

ggsave(file.path(fig_dir, "top_coefficients.png"), p_coef,
       width = 9.5, height = 6, dpi = 150, bg = "white")

cat("\nSaved 4 figures to:", fig_dir, "\n")
