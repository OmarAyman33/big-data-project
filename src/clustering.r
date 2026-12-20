# k-means clustering on cleaned student data

set.seed(42)

library(cluster)
library(lattice)

# resolve paths from project root or src folder
if (file.exists("data/cleaned_data.rds")) {
  root_dir <- "."
} else if (file.exists("../data/cleaned_data.rds")) {
  root_dir <- ".."
} else {
  stop("Could not find data/cleaned_data.rds.")
}

fig_dir <- file.path(root_dir, "figures", "clustering")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
png(file.path(fig_dir, "cluster_%02d.png"), width = 1100, height = 650, res = 110)

# load cleaned data
df <- readRDS(file.path(root_dir, "data", "cleaned_data.rds"))
df$target <- factor(df$target, levels = c("Dropout", "Enrolled", "Graduate"))
target_cols <- c("tomato", "gold", "steelblue")

# drop target so clustering is unsupervised
df_unsup <- df
df_unsup$target <- NULL

# compute semester pass rates
pass_rate_1 <- ifelse(df_unsup$curricular_units_1st_sem_enrolled > 0,
                      df_unsup$curricular_units_1st_sem_approved /
                        df_unsup$curricular_units_1st_sem_enrolled, 0)
pass_rate_2 <- ifelse(df_unsup$curricular_units_2nd_sem_enrolled > 0,
                      df_unsup$curricular_units_2nd_sem_approved /
                        df_unsup$curricular_units_2nd_sem_enrolled, 0)
df_unsup$pass_rate_1 <- pass_rate_1
df_unsup$pass_rate_2 <- pass_rate_2

# select and standardize 6 core academic features
cluster_features <- c(
  "curricular_units_1st_sem_approved",
  "curricular_units_1st_sem_grade",
  "pass_rate_1",
  "curricular_units_2nd_sem_approved",
  "curricular_units_2nd_sem_grade",
  "pass_rate_2"
)
feature_short_labels <- c(
  "Sem1 Approved", "Sem1 Grade", "Sem1 Pass Rate",
  "Sem2 Approved", "Sem2 Grade", "Sem2 Pass Rate"
)

X_raw <- df_unsup[, cluster_features]
X_scaled <- scale(X_raw)

# baseline with all 19 numeric features
orig_num_cols <- names(df)[sapply(df, is.numeric)]
X_all19_scaled <- scale(df[, orig_num_cols])

# purity and adjusted rand index helpers
compute_purity <- function(true_labels, pred_clusters) {
  ct <- table(true_labels, pred_clusters)
  sum(apply(ct, 2, max)) / sum(ct) * 100
}

compute_ari <- function(true_labels, pred_clusters) {
  ct <- table(true_labels, pred_clusters)
  n <- sum(ct)
  sum_c <- sum(choose(ct, 2))
  sum_a <- sum(choose(rowSums(ct), 2))
  sum_b <- sum(choose(colSums(ct), 2))
  expected <- (sum_a * sum_b) / choose(n, 2)
  (sum_c - expected) / (0.5 * (sum_a + sum_b) - expected)
}

# evaluate k = 1..10
dist_mat <- dist(X_scaled, method = "euclidean")
k_values <- 1:10
n_obs <- nrow(X_scaled)
wss_vec <- numeric(length(k_values))
var_exp_vec <- numeric(length(k_values))
sil_vec <- rep(NA_real_, length(k_values))
ch_vec <- rep(NA_real_, length(k_values))

for (i in seq_along(k_values)) {
  k <- k_values[i]
  set.seed(42)
  km_tmp <- kmeans(X_scaled, centers = k, nstart = 25, iter.max = 100)
  wss_vec[i] <- km_tmp$tot.withinss
  var_exp_vec[i] <- (km_tmp$betweenss / km_tmp$totss) * 100

  if (k >= 2) {
    sil_vec[i] <- mean(silhouette(km_tmp$cluster, dist_mat)[, 3])
    ch_vec[i] <- (km_tmp$betweenss / (k - 1)) / (km_tmp$tot.withinss / (n_obs - k))
  }
}

k_eval_table <- data.frame(
  k = k_values,
  Tot_WSS = round(wss_vec, 1),
  Var_Explained_Pct = round(var_exp_vec, 2),
  Avg_Silhouette = round(sil_vec, 3),
  Calinski_Harabasz = round(ch_vec, 1)
)
print(k_eval_table, row.names = FALSE)

# elbow and silhouette plots
par(mfrow = c(1, 2), mar = c(5, 4.5, 4, 2))
plot(k_values, wss_vec, type = "b", pch = 19, lwd = 2, col = "steelblue",
     xlab = "Number of Clusters (k)", ylab = "Total Within-Cluster Sum of Squares (WSS)",
     main = "Elbow Method (6 Academic Features)", xaxt = "n")
axis(1, at = k_values)
abline(v = 3, col = "firebrick", lty = 2, lwd = 2)
points(3, wss_vec[3], col = "firebrick", pch = 19, cex = 1.6)
text(3.3, wss_vec[3] + max(wss_vec) * 0.05, "Chosen k = 3\n(78.6% var.)",
     adj = 0, col = "firebrick", cex = 0.85, font = 2)

plot(k_values[-1], sil_vec[-1], type = "b", pch = 19, lwd = 2, col = "darkgreen",
     xlab = "Number of Clusters (k)", ylab = "Average Silhouette Width",
     main = "Silhouette Method (k = 2 to 10)", xaxt = "n",
     ylim = c(min(sil_vec[-1]) - 0.05, max(sil_vec[-1]) + 0.09))
axis(1, at = k_values[-1])
abline(v = 3, col = "firebrick", lty = 2, lwd = 2)
sil_x_off <- c(0, 0.38, 0, 0, 0.15, 0, 0, 0, 0)
text(k_values[-1] + sil_x_off, sil_vec[-1] + 0.025,
     labels = sprintf("%.3f", sil_vec[-1]),
     cex = 0.78, col = "gray20")
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

# compare all 19 numeric features vs 6 academic features at k = 3
set.seed(42)
km_all19 <- kmeans(X_all19_scaled, centers = 3, nstart = 25, iter.max = 100)
sil_all19 <- mean(silhouette(km_all19$cluster, dist(X_all19_scaled))[, 3])
purity_all19 <- compute_purity(df$target, km_all19$cluster)

set.seed(42)
km_sel6 <- kmeans(X_scaled, centers = 3, nstart = 25, iter.max = 100)
feat_comp <- data.frame(
  Feature_Set = c("All 19 Numeric Features", "Selected 6 Academic Features"),
  Num_Features = c(ncol(X_all19_scaled), ncol(X_scaled)),
  Tot_WSS = round(c(km_all19$tot.withinss, km_sel6$tot.withinss), 1),
  Var_Explained_Pct = round(c(km_all19$betweenss / km_all19$totss * 100,
                              km_sel6$betweenss / km_sel6$totss * 100), 2),
  Avg_Silhouette = round(c(sil_all19, sil_vec[3]), 3),
  Target_Purity_Pct = round(c(purity_all19, compute_purity(df$target, km_sel6$cluster)), 2)
)
print(feat_comp, row.names = FALSE)

# compare kmeans algorithms at k = 3
algos <- c("Hartigan-Wong", "Lloyd", "MacQueen")
algo_results <- data.frame(
  Algorithm = algos,
  Tot_WSS = numeric(length(algos)),
  Var_Explained_Pct = numeric(length(algos)),
  Iterations = integer(length(algos))
)
for (i in seq_along(algos)) {
  set.seed(42)
  km_alg <- kmeans(X_scaled, centers = 3, nstart = 25, iter.max = 100, algorithm = algos[i])
  algo_results$Tot_WSS[i] <- round(km_alg$tot.withinss, 2)
  algo_results$Var_Explained_Pct[i] <- round(km_alg$betweenss / km_alg$totss * 100, 2)
  algo_results$Iterations[i] <- km_alg$iter
}
print(algo_results, row.names = FALSE)

# fit final k-means model
set.seed(42)
kc <- kmeans(X_scaled, centers = 3, nstart = 25, iter.max = 100, algorithm = "Hartigan-Wong")

# order clusters from lowest to highest 2nd-sem grade
raw_g2_means <- tapply(X_raw$curricular_units_2nd_sem_grade, kc$cluster, mean)
raw_order <- order(raw_g2_means)
label_map <- integer(3)
label_map[raw_order] <- 1:3
cluster_id <- label_map[kc$cluster]

cluster_names_full <- c(
  "C1: Disengaged / High-Risk",
  "C2: Struggling / At-Risk",
  "C3: High-Performing / On-Track"
)
cluster_names_short <- c("C1: Disengaged", "C2: Struggling", "C3: On-Track")
cluster_cols <- c("firebrick", "darkorange", "forestgreen")

df_clustered <- df
df_clustered$pass_rate_1 <- pass_rate_1
df_clustered$pass_rate_2 <- pass_rate_2
df_clustered$cluster_id <- cluster_id
df_clustered$cluster_label <- factor(cluster_id, levels = 1:3, labels = cluster_names_full)
df_clustered$cluster_short <- factor(cluster_id, levels = 1:3, labels = cluster_names_short)

centers_ordered <- kc$centers[raw_order, , drop = FALSE]
rownames(centers_ordered) <- cluster_names_short
withinss_ordered <- kc$withinss[raw_order]
sizes_ordered <- as.integer(table(cluster_id))

# print final cluster summary and centroids
summary_df <- data.frame(
  Cluster = cluster_names_full,
  Size = sizes_ordered,
  Share_Pct = round(sizes_ordered / n_obs * 100, 1),
  Within_SS = round(withinss_ordered, 1),
  Avg_WSS_per_Student = round(withinss_ordered / sizes_ordered, 2)
)
print(summary_df, row.names = FALSE)
cat(sprintf("Total WSS: %.2f | Between SS: %.2f | Var Explained: %.2f%%\n",
            kc$tot.withinss, kc$betweenss, kc$betweenss / kc$totss * 100))

centers_print <- round(centers_ordered, 3)
colnames(centers_print) <- feature_short_labels
print(centers_print)

centroids_raw <- aggregate(X_raw, by = list(Cluster = df_clustered$cluster_short), FUN = mean)
centroids_raw_print <- centroids_raw
colnames(centroids_raw_print)[-1] <- feature_short_labels
centroids_raw_print[-1] <- round(centroids_raw_print[-1], 2)
print(centroids_raw_print, row.names = FALSE)

# internal silhouette evaluation
sil_final <- silhouette(df_clustered$cluster_id, dist_mat)
overall_sil <- mean(sil_final[, 3])
sil_by_cluster <- round(tapply(sil_final[, 3], df_clustered$cluster_label, mean), 3)
cat(sprintf("Overall Avg Silhouette: %.3f\n", overall_sil))
print(sil_by_cluster)

par(mar = c(5, 4, 4, 2))
plot(sil_final, col = cluster_cols, border = NA,
     main = "Silhouette Plot for K-Means Clustering (k = 3)")
abline(v = overall_sil, col = "navy", lty = 2, lwd = 2)
text(overall_sil + 0.015, n_obs * 0.06,
     labels = sprintf("Mean = %.2f", overall_sil),
     adj = 0, col = "navy", cex = 0.85, font = 2)
par(mar = c(5, 4, 4, 2) + 0.1)

# external evaluation vs actual target
ct <- table(Target = df_clustered$target, Cluster = df_clustered$cluster_short)
ct_pct <- round(prop.table(ct, margin = 2) * 100, 1)
print(ct)
print(ct_pct)

purity_final <- compute_purity(df_clustered$target, df_clustered$cluster_id)
ari_final <- compute_ari(df_clustered$target, df_clustered$cluster_id)
chi_res <- chisq.test(ct)
cat(sprintf("Purity: %.2f%% | ARI: %.3f | Chi-sq = %.2f (df = %d, p = %s)\n",
            purity_final, ari_final, chi_res$statistic,
            chi_res$parameter, format.pval(chi_res$p.value, digits = 4)))

# cluster scatterplots with unscaled centroids
par(mfrow = c(1, 2), mar = c(5, 4.5, 4, 2))
plot(jitter(df_clustered$curricular_units_1st_sem_grade, amount = 0.15),
     jitter(df_clustered$curricular_units_2nd_sem_grade, amount = 0.15),
     col = adjustcolor(cluster_cols[cluster_id], alpha.f = 0.45),
     pch = 16, cex = 0.65,
     xlab = "1st Sem Grade (0 - 20)", ylab = "2nd Sem Grade (0 - 20)",
     main = "Clusters: Sem 1 vs Sem 2 Grade")
points(centroids_raw$curricular_units_1st_sem_grade,
       centroids_raw$curricular_units_2nd_sem_grade,
       pch = 23, bg = cluster_cols, col = "black", cex = 2.1, lwd = 1.8)
legend("topleft", legend = c(cluster_names_short, "Centroids"),
       col = c(cluster_cols, "black"), pt.bg = c(NA, NA, NA, "white"),
       pch = c(16, 16, 16, 23), pt.cex = c(1, 1, 1, 1.4),
       bty = "n", cex = 0.85)

plot(jitter(df_clustered$curricular_units_1st_sem_approved, amount = 0.25),
     jitter(df_clustered$curricular_units_2nd_sem_approved, amount = 0.25),
     col = adjustcolor(cluster_cols[cluster_id], alpha.f = 0.45),
     pch = 16, cex = 0.65,
     xlab = "1st Sem Approved Units", ylab = "2nd Sem Approved Units",
     main = "Clusters: Sem 1 vs Sem 2 Approved Units")
points(centroids_raw$curricular_units_1st_sem_approved,
       centroids_raw$curricular_units_2nd_sem_approved,
       pch = 23, bg = cluster_cols, col = "black", cex = 2.1, lwd = 1.8)
legend("topleft", legend = c(cluster_names_short, "Centroids"),
       col = c(cluster_cols, "black"), pt.bg = c(NA, NA, NA, "white"),
       pch = c(16, 16, 16, 23), pt.cex = c(1, 1, 1, 1.4),
       bty = "n", cex = 0.85)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

# 2D PCA projection: clusters vs actual target
pca <- prcomp(X_scaled, center = FALSE, scale. = FALSE)
pca_var_pct <- round((pca$sdev^2 / sum(pca$sdev^2)) * 100, 1)
centers_pca <- centers_ordered %*% pca$rotation

par(mfrow = c(1, 2), mar = c(5, 4.5, 4, 2))
plot(pca$x[, 1], pca$x[, 2],
     col = adjustcolor(cluster_cols[cluster_id], alpha.f = 0.45),
     pch = 16, cex = 0.65,
     xlab = paste0("PC1 (", pca_var_pct[1], "% variance)"),
     ylab = paste0("PC2 (", pca_var_pct[2], "% variance)"),
     main = "PCA Projection by K-Means Cluster")
points(centers_pca[, 1], centers_pca[, 2],
       pch = 23, bg = cluster_cols, col = "black", cex = 2.2, lwd = 2)
legend("bottomright", legend = c(cluster_names_short, "Centroid"),
       col = c(cluster_cols, "black"), pt.bg = c(NA, NA, NA, "white"),
       pch = c(16, 16, 16, 23), pt.cex = c(1, 1, 1, 1.4),
       bty = "n", cex = 0.85)

plot(pca$x[, 1], pca$x[, 2],
     col = adjustcolor(target_cols[df_clustered$target], alpha.f = 0.45),
     pch = 16, cex = 0.65,
     xlab = paste0("PC1 (", pca_var_pct[1], "% variance)"),
     ylab = paste0("PC2 (", pca_var_pct[2], "% variance)"),
     main = "PCA Projection by Actual Target Outcome")
legend("bottomright", legend = levels(df_clustered$target),
       col = target_cols, pch = 16, pt.cex = 1, bty = "n", cex = 0.9)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

# cluster sizes and target breakdown
par(mfrow = c(1, 2), mar = c(5, 4.5, 4, 2))
bp_sz <- barplot(sizes_ordered, names.arg = c("C1:\nDisengaged", "C2:\nStruggling", "C3:\nOn-Track"),
                 col = cluster_cols, ylim = c(0, max(sizes_ordered) * 1.2),
                 ylab = "Number of Students", main = "Cluster Sizes (k = 3)",
                 cex.names = 0.9, mgp = c(3, 1.4, 0))
size_lbls <- paste0(sizes_ordered, " (", round(sizes_ordered / n_obs * 100, 1), "%)")
text(bp_sz, sizes_ordered + max(sizes_ordered) * 0.04, labels = size_lbls, cex = 0.88, font = 2)

bp_ct <- barplot(ct_pct, beside = TRUE, col = target_cols,
                 ylim = c(0, 102), ylab = "Percentage within Cluster (%)",
                 main = "Actual Outcome Distribution per Cluster",
                 names.arg = c("C1:\nDisengaged", "C2:\nStruggling", "C3:\nOn-Track"),
                 cex.names = 0.9, mgp = c(3, 1.4, 0),
                 legend.text = rownames(ct_pct),
                 args.legend = list(x = "top", horiz = TRUE, bty = "n", cex = 0.9))
text(bp_ct, ct_pct + 3.2, labels = paste0(round(ct_pct, 0), "%"), cex = 0.78)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

# standardized centroid profile plot
par(mar = c(5.2, 4.5, 4, 2))
y_lim_prof <- c(min(centers_ordered) - 0.35, max(centers_ordered) + 0.65)
plot(seq_along(cluster_features), centers_ordered[1, ], type = "n",
     xaxt = "n", ylim = y_lim_prof,
     xlab = "", ylab = "Standardized Mean (Z-Score)",
     main = "Standardized Cluster Centroid Profiles (k = 3)")
axis(1, at = seq_along(cluster_features),
     labels = c("Sem 1\nApproved", "Sem 1\nGrade", "Sem 1\nPass Rate",
                "Sem 2\nApproved", "Sem 2\nGrade", "Sem 2\nPass Rate"),
     padj = 0.5, cex.axis = 0.92)
abline(h = 0, col = "gray50", lty = 2, lwd = 1.5)
grid(nx = NA, ny = NULL, col = "gray88", lty = 3)
for (j in 1:3) {
  lines(seq_along(cluster_features), centers_ordered[j, ],
        col = cluster_cols[j], lwd = 3, type = "b", pch = 19, cex = 1.3)
}
legend("top", legend = cluster_names_full, col = cluster_cols,
       lwd = 3, pch = 19, horiz = TRUE, bty = "n", cex = 0.85)
par(mar = c(5, 4, 4, 2) + 0.1)

# boxplots of the 6 clustering features
par(mfrow = c(2, 3), mar = c(4.5, 4, 3.5, 1.5))
y_labels_box <- c("Units", "Grade (0 - 20)", "Pass Rate (0 - 1)",
                  "Units", "Grade (0 - 20)", "Pass Rate (0 - 1)")
for (i in seq_along(cluster_features)) {
  boxplot(df_clustered[[cluster_features[i]]] ~ df_clustered$cluster_short,
          col = cluster_cols, xlab = "", ylab = y_labels_box[i],
          main = feature_short_labels[i], cex.axis = 0.85)
}
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

# external demographic and financial profiling (not used in k-means)
to_binary_num <- function(x) as.numeric(as.character(x))
df_clustered$tuition_ok_num <- to_binary_num(df_clustered$tuition_fees_up_to_date)
df_clustered$scholar_num    <- to_binary_num(df_clustered$scholarship_holder)
df_clustered$debtor_num     <- to_binary_num(df_clustered$debtor)
df_clustered$male_num       <- to_binary_num(df_clustered$gender)
df_clustered$daytime_num    <- to_binary_num(df_clustered$daytime_evening_attendance)

tuition_pct_c <- tapply(df_clustered$tuition_ok_num, df_clustered$cluster_short, mean) * 100
scholar_pct_c <- tapply(df_clustered$scholar_num, df_clustered$cluster_short, mean) * 100
debtor_pct_c  <- tapply(df_clustered$debtor_num, df_clustered$cluster_short, mean) * 100

par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3.5, 2))
boxplot(age_at_enrollment ~ cluster_short, data = df_clustered,
        col = cluster_cols, xlab = "", ylab = "Age (Years)",
        main = "Age at Enrollment by Cluster")
boxplot(admission_grade ~ cluster_short, data = df_clustered,
        col = cluster_cols, xlab = "", ylab = "Admission Grade (0 - 20)",
        main = "Admission Grade by Cluster")
bp_tu <- barplot(tuition_pct_c, col = cluster_cols, ylim = c(0, 118),
                 ylab = "Students (%)", main = "Tuition Fees Up-to-Date by Cluster")
text(bp_tu, tuition_pct_c + 5.5, labels = paste0(round(tuition_pct_c, 1), "%"), cex = 0.9, font = 2)
fin_mat <- rbind("Scholarship Holder" = scholar_pct_c, "Debtor" = debtor_pct_c)
bp_fin <- barplot(fin_mat, beside = TRUE, col = c("steelblue", "indianred"),
                  ylim = c(0, 50), ylab = "Students (%)",
                  main = "Scholarship & Debtor Rates by Cluster",
                  legend.text = rownames(fin_mat),
                  args.legend = list(x = "topright", bty = "n", cex = 0.85))
text(bp_fin, fin_mat + 2.2, labels = paste0(round(fin_mat, 1), "%"), cex = 0.8)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

# 2nd-sem grade density by cluster
print(densityplot(~ curricular_units_2nd_sem_grade,
                  group = cluster_label,
                  data = df_clustered,
                  auto.key = list(columns = 3, title = "Cluster", cex = 0.85),
                  par.settings = list(superpose.line = list(col = cluster_cols, lwd = 2.5)),
                  xlab = "2nd Semester Grade (0 - 20)",
                  main = "2nd Semester Grade Density by K-Means Cluster"))

# external profile table and ANOVA tests
ext_profile <- data.frame(
  Cluster = cluster_names_short,
  Mean_Age = round(as.numeric(tapply(df_clustered$age_at_enrollment, df_clustered$cluster_id, mean)), 2),
  Mean_Adm_Grade = round(as.numeric(tapply(df_clustered$admission_grade, df_clustered$cluster_id, mean)), 2),
  Mean_Prev_Grade = round(as.numeric(tapply(df_clustered$previous_qualification_grade, df_clustered$cluster_id, mean)), 2),
  Tuition_OK_Pct = round(as.numeric(tuition_pct_c), 1),
  Scholarship_Pct = round(as.numeric(scholar_pct_c), 1),
  Debtor_Pct = round(as.numeric(debtor_pct_c), 1),
  Male_Pct = round(as.numeric(tapply(df_clustered$male_num, df_clustered$cluster_id, mean) * 100), 1),
  Daytime_Pct = round(as.numeric(tapply(df_clustered$daytime_num, df_clustered$cluster_id, mean) * 100), 1)
)
print(ext_profile, row.names = FALSE)

aov_age <- aov(age_at_enrollment ~ cluster_short, data = df_clustered)
print(summary(aov_age))
print(TukeyHSD(aov_age))

aov_adm <- aov(admission_grade ~ cluster_short, data = df_clustered)
print(summary(aov_adm))
print(TukeyHSD(aov_adm))

# 70/30 train-test validation
set.seed(42)
ind <- sample(2, nrow(X_raw), prob = c(0.7, 0.3), replace = TRUE)
X_train_raw <- X_raw[ind == 1, ]
X_test_raw  <- X_raw[ind == 2, ]
y_train <- df_clustered$target[ind == 1]
y_test  <- df_clustered$target[ind == 2]

# scale using train mean and sd only
train_mu <- colMeans(X_train_raw)
train_sd <- apply(X_train_raw, 2, sd)
X_train_sc <- scale(X_train_raw, center = train_mu, scale = train_sd)
X_test_sc  <- scale(X_test_raw,  center = train_mu, scale = train_sd)

# fit on train and align cluster labels
set.seed(42)
km_train <- kmeans(X_train_sc, centers = 3, nstart = 25, iter.max = 100, algorithm = "Hartigan-Wong")
tr_order <- order(tapply(X_train_raw$curricular_units_2nd_sem_grade, km_train$cluster, mean))
tr_map <- integer(3)
tr_map[tr_order] <- 1:3
train_clusters <- tr_map[km_train$cluster]
train_centers_ordered <- km_train$centers[tr_order, , drop = FALSE]

# assign test points to nearest train centroid
assign_nearest_centroid <- function(X_mat, centers_mat) {
  dists <- matrix(0, nrow = nrow(X_mat), ncol = nrow(centers_mat))
  for (j in seq_len(nrow(centers_mat))) {
    dists[, j] <- rowSums(sweep(X_mat, 2, centers_mat[j, ], FUN = "-")^2)
  }
  max.col(-dists, ties.method = "first")
}
test_clusters <- assign_nearest_centroid(X_test_sc, train_centers_ordered)

# compare train vs test metrics
train_sil <- mean(silhouette(train_clusters, dist(X_train_sc))[, 3])
test_sil  <- mean(silhouette(test_clusters, dist(X_test_sc))[, 3])
train_shares <- round(as.numeric(table(factor(train_clusters, levels = 1:3))) / nrow(X_train_sc) * 100, 1)
test_shares  <- round(as.numeric(table(factor(test_clusters,  levels = 1:3))) / nrow(X_test_sc)  * 100, 1)
train_drop <- round(sapply(1:3, function(c_id) mean(y_train[train_clusters == c_id] == "Dropout") * 100), 1)
test_drop  <- round(sapply(1:3, function(c_id) mean(y_test[test_clusters == c_id] == "Dropout") * 100), 1)

gen_comp <- data.frame(
  Metric = c("Sample Size (n)", "Mean Silhouette Width", "Target Purity (%)",
             "C1 Disengaged Share (%)", "C2 Struggling Share (%)", "C3 On-Track Share (%)",
             "C1 Dropout Rate (%)", "C2 Dropout Rate (%)", "C3 Dropout Rate (%)"),
  Train_70pct = c(nrow(X_train_sc), round(train_sil, 3), round(compute_purity(y_train, train_clusters), 2),
                  train_shares, train_drop),
  Test_30pct  = c(nrow(X_test_sc),  round(test_sil, 3),  round(compute_purity(y_test, test_clusters), 2),
                  test_shares, test_drop)
)
print(gen_comp, row.names = FALSE)

dev.off()
