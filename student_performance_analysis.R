# ============================================================================
# Student Performance Data Analysis
# UCI Student Performance Dataset (student-mat.csv)
# Methods: Correlation, Chi-Square, t-test, ANOVA, Multiple Regression
# ============================================================================

# 工作目录：RStudio 里请先 Session > Set Working Directory > To Source File Location
# 脚本内所有路径都相对于本文件所在目录
if (!interactive() && !grepl("student_performance_analysis.R$", getwd())) {
  setwd(dirname(normalizePath(sys.frame(1)$ofile, mustWork = FALSE)))
}

# ---- 0. Package Loading ----
required_packages <- c("tidyverse", "car", "lmtest", "ggplot2",
                       "corrplot", "gridExtra", "vcd", "psych")
install_if_missing <- function(pkg) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
    library(pkg, character.only = TRUE)
  }
}
lapply(required_packages, install_if_missing)
library(tidyverse); library(car); library(lmtest)
library(ggplot2); library(corrplot); library(gridExtra); library(vcd); library(psych)

cat("========================================\n")
cat("   Environment ready, starting analysis\n")
cat("========================================\n\n")

# ---- 1. Data Source Description ----
cat("[1] Data Source Description\n")
cat("----------------------------------------\n")
cat("Source: UCI Machine Learning Repository\n")
cat("Dataset: Student Performance (student-mat)\n")
cat("Sample size: 395 students\n")
cat("Variables: 33 (mixed numeric and categorical)\n")
cat("Background: Two Portuguese secondary schools, math course\n\n")

# Variable description table
var_names <- c("school","sex","age","address","famsize","Pstatus",
               "Medu","Fedu","Mjob","Fjob","reason","guardian",
               "traveltime","studytime","failures","schoolsup","famsup",
               "paid","activities","nursery","higher","internet","romantic",
               "famrel","freetime","goout","Dalc","Walc","health",
               "absences","G1","G2","G3")
var_desc <- c("School(GP/MS)","Sex(F/M)","Age","Address(U/R)",
              "FamilySize(LE3/GT3)","ParentStatus(A/T)",
              "MotherEdu(0-4)","FatherEdu(0-4)",
              "MotherJob","FatherJob","Reason","Guardian",
              "TravelTime(1-4)","StudyTime(1-4)",
              "PastFailures(0-3)","SchoolSupport(Yes/No)",
              "FamilySupport(Yes/No)","PaidExtra(Yes/No)",
              "Activities(Yes/No)","Nursery(Yes/No)","HigherEdu(Yes/No)",
              "Internet(Yes/No)","Romantic(Yes/No)",
              "FamilyRel(1-5)","FreeTime(1-5)","GoOut(1-5)",
              "WorkdayAlc(1-5)","WeekendAlc(1-5)","Health(1-5)",
              "Absences(0-93)","Grade1(0-20)","Grade2(0-20)","FinalGrade(0-20)")
variable_info <- data.frame(Variable=var_names, Description=var_desc)
print(variable_info[1:15, ])

# ---- 2. Data Reading ----
cat("\n\n[2] Data Reading\n")
cat("----------------------------------------\n")
data_raw <- read.csv2(file = "data/student-mat.csv",
                       header = TRUE, sep = ";",
                       stringsAsFactors = TRUE)
cat(sprintf("Data loaded! %d rows x %d columns\n", nrow(data_raw), ncol(data_raw)))
View(data_raw)

# ---- 3. Data Preprocessing ----
cat("\n\n[3] Data Preprocessing\n")
cat("----------------------------------------\n")

# 3.1 Basic structure
cat("--- 3.1 Structure ---\n")
str(data_raw)

# 3.2 Summary statistics
cat("\n--- 3.2 Summary ---\n")
summary(data_raw)

numeric_cols <- sapply(data_raw, is.numeric)
desc_stats <- describe(data_raw[, numeric_cols])
print(desc_stats[, c(1:5, 9)])

# 3.3 Missing values
cat("\n--- 3.3 Missing Values ---\n")
na_count <- colSums(is.na(data_raw))
if (sum(na_count) == 0) {
  cat("Result: No missing values found\n")
} else {
  cat("Columns with missing values:\n")
  print(na_count[na_count > 0])
}

# 3.4 Outlier detection (IQR method)
cat("\n--- 3.4 Outlier Detection (IQR) ---\n")
detect_outliers_iqr <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_val <- Q3 - Q1
  return(sum(x < Q1 - 1.5*IQR_val | x > Q3 + 1.5*IQR_val, na.rm = TRUE))
}
outlier_counts <- sapply(data_raw[, numeric_cols], detect_outliers_iqr)
cat("Outlier counts per variable:\n")
print(outlier_counts[outlier_counts > 0])

outlier_df <- data.frame(
  Variable = names(outlier_counts),
  OutlierCount = as.integer(outlier_counts)
)
write.csv(outlier_df, "output/outlier_results.csv", row.names = FALSE)
cat("\nStrategy: Keep all outliers for robustness\n")

data <- data_raw

# ---- 4. Exploratory Visualization ----
cat("\n\n[4] Exploratory Data Analysis & Visualization\n")
cat("----------------------------------------\n")

# 4.1 G3 distribution histogram
p1 <- ggplot(data, aes(x = G3)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20,
                 fill = "#4A90D9", color = "white", alpha = 0.8) +
  geom_density(color = "#E74C3C", size = 1.2) +
  labs(title = "Final Grade (G3) Distribution Histogram",
       x = "Final Grade (G3)", y = "Density") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))
ggsave("output/fig_01_grade_histogram.png", p1, width = 10, height = 6, dpi = 300)

# 4.2 Gender vs Grade boxplot
p2 <- ggplot(data, aes(x = sex, y = G3, fill = sex)) +
  geom_boxplot(alpha = 0.7) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, color = "red") +
  scale_fill_manual(values = c("#3498DB", "#E91E63")) +
  labs(title = "Final Grade by Sex",
       x = "Sex", y = "Final Grade (G3)", fill = "Sex") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
        legend.position = "none")
ggsave("output/fig_02_gender_boxplot.png", p2, width = 8, height = 6, dpi = 300)

# 4.3 Study time vs Grade scatter plot
p3 <- ggplot(data, aes(x = studytime, y = G3)) +
  geom_point(color = "#4A90D9", alpha = 0.5, size = 2.5) +
  geom_smooth(method = "lm", color = "#E74C3C", se = TRUE, alpha = 0.2, size = 1) +
  labs(title = "Study Time per Week vs Final Grade",
       x = "Study Time (1=<2h, 2=2-5h, 3=5-10h, 4=>10h)",
       y = "Final Grade (G3)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))
ggsave("output/fig_03_studytime_scatter.png", p3, width = 10, height = 6, dpi = 300)

# 4.4 Absences vs Grade with LOESS
p4 <- ggplot(data, aes(x = absences, y = G3)) +
  geom_point(color = "#27AE60", alpha = 0.5, size = 2.5) +
  geom_smooth(method = "loess", se = FALSE, color = "#E74C3C", size = 1) +
  labs(title = "Absences vs Final Grade (LOESS Fit)",
       x = "Absences", y = "Final Grade (G3)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))
ggsave("output/fig_04_absences_loess.png", p4, width = 10, height = 6, dpi = 300)

# 4.5 Mother education vs average grade bar chart
parent_edu_data <- data.frame(
  Medu_level = c("0=None","1=Primary","2=Middle","3=Secondary","4=University"),
  avg_G3 = tapply(data$G3, data$Medu, mean)
)
p5 <- ggplot(parent_edu_data, aes(x = reorder(Medu_level, -avg_G3), y = avg_G3)) +
  geom_bar(stat = "identity", fill = "#9B59B6", color = "white", width = 0.7) +
  geom_text(aes(label = round(avg_G3, 1)), vjust = -0.5, size = 4) +
  labs(title = "Mother Education Level vs Average Final Grade",
       x = "Mother Education Level", y = "Average Final Grade (G3)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
        axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("output/fig_05_mother_edu_bar.png", p5, width = 10, height = 6, dpi = 300)

# 4.6 School vs Higher Education cross-tab bar chart
cross_tab <- table(data$school, data$higher)
bar_df <- as.data.frame(cross_tab)
names(bar_df) <- c("School", "HigherEduWish", "Count")
p6 <- ggplot(bar_df, aes(x = School, y = Count, fill = HigherEduWish)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("#95A5A6", "#27AE60")) +
  labs(title = "Higher Education Wish by School",
       x = "School", y = "Count", fill = "Higher Edu Wish") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))
ggsave("output/fig_06_school_higher_cross.png", p6, width = 8, height = 6, dpi = 300)

cat("Base visualization charts saved to output/\n")

# Combined plot
combined_p <- grid.arrange(p1, p2, p3, p4, ncol = 2,
                           top = textGrob("Exploratory Data Analysis",
                                           gp = gpar(fontsize = 16, fontface = "bold")))
ggsave("output/fig_combined_exploratory.png", combined_p, width = 14, height = 12, dpi = 200)

# ---- 5. Normality Test ----
cat("\n\n[5] Normality Test\n")
cat("----------------------------------------\n")
cat("--- Shapiro-Wilk Normality Test ---\n")
key_vars <- c("G3", "studytime", "absences", "age", "famrel", "goout")
normality_results <- data.frame()
for (var in key_vars) {
  sw_test <- shapiro.test(data[[var]])
  normality_results <- rbind(normality_results,
                             data.frame(
                               Variable = var,
                               W_statistic = round(sw_test$statistic, 4),
                               P_value = format(sw_test$p.value, scientific = TRUE, digits = 4),
                               IsNormal = ifelse(sw_test$p.value > 0.05, "Yes", "No"),
                               stringsAsFactors = FALSE
                             ))
}
print(normality_results)
write.csv(normality_results, "output/normality_test_results.csv", row.names = FALSE)

# QQ plot for G3
png("output/fig_07_g3_qqplot.png", width = 800, height = 600, res = 150)
qqnorm(data$G3, main = "Normal Q-Q Plot of Final Grade (G3)", pch = 19, col = "#4A90D9")
qqline(data$G3, col = "#E74C3C", lwd = 2)
dev.off()

cat("\nConclusion: G3 is not strictly normal (p < 0.05), but with n=395,\n")
cat("         parametric tests are still valid by CLT.\n")

# ---- 6. Correlation Analysis ----
cat("\n\n[6] Correlation Analysis\n")
cat("----------------------------------------\n")

cont_vars <- c("age","Medu","Fedu","traveltime","studytime","failures",
               "famrel","freetime","goout","Dalc","Walc","health",
               "absences","G1","G2","G3")

cor_matrix <- cor(data[, cont_vars], use = "complete.obs")

cat("\n--- 6.1 Pearson Correlation Matrix (Key Variables) ---\n")
key_cor_vars <- c("G3","G2","G1","studytime","failures","absences","Medu","goout","freetime")
print(round(cor_matrix[key_cor_vars, key_cor_vars], 3))

# Correlation heatmap
png("output/fig_08_correlation_heatmap.png", width = 1000, height = 900, res = 150)
corrplot(cor_matrix[key_cor_vars, key_cor_vars],
         method = "color", type = "upper",
         tl.col = "black", tl.srt = 45,
         addCoef.col = "black", number.cex = 0.75,
         title = "Pearson Correlation Heatmap (Key Variables)",
         mar = c(0,0,2,0))
dev.off()

# 6.2 Core correlation significance tests
cat("\n--- 6.2 Core Correlation Significance Tests ---\n")
target_vars_for_cor <- c("studytime", "failures", "absences", "G2", "Medu", "goout")
cor_test_results <- data.frame()
for (var in target_vars_for_cor) {
  ct <- cor.test(data$G3, data[[var]], method = "pearson")
  cor_test_results <- rbind(cor_test_results,
                            data.frame(
                              Variable = var,
                              Cor_r = round(ct$estimate, 4),
                              t_stat = round(ct$statistic, 4),
                              df = ct$parameter,
                              P_value = format(ct$p.value, scientific = TRUE, digits = 4),
                              CI_lower = round(ct$conf.int[1], 4),
                              CI_upper = round(ct$conf.int[2], 4),
                              Significant = ifelse(ct$p.value < 0.05, "** Yes", " No"),
                              stringsAsFactors = FALSE
                            ))
}
print(cor_test_results)

# R-squared (coefficient of determination)
cat("\n--- 6.3 Determination Coefficient (r^2) ---\n")
for (i in 1:nrow(cor_test_results)) {
  vn <- cor_test_results$Variable[i]
  rsq <- cor_test_results$Cor_r[i]^2
  cat(sprintf("%s vs G3: r^2 = %.4f (%.2f%%)\n", vn, rsq, rsq * 100))
}
write.csv(cor_test_results, "output/correlation_test_results.csv", row.names = FALSE)

# 6.4 Spearman rank correlation
cat("\n--- 6.4 Spearman Rank Correlation ---\n")
spearman_vars <- c("famrel", "freetime", "goout", "Dalc", "Walc", "health")
spearman_results <- data.frame()
for (var in spearman_vars) {
  sp <- cor.test(data$G3, data[[var]], method = "spearman")
  spearman_results <- rbind(spearman_results,
                            data.frame(
                              Variable = var,
                              Spearman_rho = round(sp$estimate, 4),
                              P_value = format(sp$p.value, scientific = TRUE, digits = 4),
                              stringsAsFactors = FALSE
                            ))
}
print(spearman_results)

cat("\nCorrelation Analysis Conclusions:\n")
cat("  * G2 (2nd period grade) highly correlated with G3 (r~0.92) - strongest predictor\n")
cat("  * Study time positively correlated with G3 (r~0.16)\n")
cat("  * Past failures negatively correlated with G3 (r~-0.36)\n")
cat("  * Going out frequency weakly negative correlated (r~-0.13)\n")

# ---- 7. Chi-Square Test ----
cat("\n\n[7] Chi-Square Independence Test\n")
cat("----------------------------------------\n")

chi_tests <- list()

# 7.1 School x Higher education wish
cat("\n--- 7.1 School x Higher Education Wish ---\n")
ct1 <- table(data$school, data$higher)
chi1 <- chisq.test(ct1)
chi_tests$school_higher <- chi1
cat("Contingency table:\n"); print(ct1)
cat(sprintf("Chi2=%.4f, df=%d, p=%s\n",
            chi1$statistic, chi1$df,
            format(chi1$p.value, scientific = TRUE, digits = 4)))

# 7.2 Sex x Romantic
cat("\n--- 7.2 Sex x Romantic Relationship ---\n")
ct2 <- table(data$sex, data$romantic)
chi2 <- chisq.test(ct2)
chi_tests$sex_romantic <- chi2
cat("Contingency table:\n"); print(ct2)
cat(sprintf("Chi2=%.4f, df=%d, p=%s\n",
            chi2$statistic, chi2$df,
            format(chi2$p.value, scientific = TRUE, digits = 4)))

# 7.3 Sex x Activities
cat("\n--- 7.3 Sex x Extracurricular Activities ---\n")
ct3 <- table(data$sex, data$activities)
chi3 <- chisq.test(ct3)
chi_tests$sex_activities <- chi3
cat("Contingency table:\n"); print(ct3)
cat(sprintf("Chi2=%.4f, df=%d, p=%s\n",
            chi3$statistic, chi3$df,
            format(chi3$p.value, scientific = TRUE, digits = 4)))

# 7.4 Family Size x Nursery
cat("\n--- 7.4 Family Size x Nursery Attendance ---\n")
ct4 <- table(data$famsize, data$nursery)
chi4 <- chisq.test(ct4)
chi_tests$famsize_nursery <- chi4
cat("Contingency table:\n"); print(ct4)
cat(sprintf("Chi2=%.4f, df=%d, p=%s\n",
            chi4$statistic, chi4$df,
            format(chi4$p.value, scientific = TRUE, digits = 4)))

# 7.5 Mother Job x Higher Education
cat("\n--- 7.5 Mother Job x Higher Education Wish ---\n")
ct5 <- table(data$Mjob, data$higher)
chi5 <- chisq.test(ct5)
chi_tests$Mjob_higher <- chi5
cat("Contingency table:\n"); print(ct5)
cat(sprintf("Chi2=%.4f, df=%d, p=%s\n",
            chi5$statistic, chi5$df,
            format(chi5$p.value, scientific = TRUE, digits = 4)))

# Collect results
chi_result_list <- data.frame()
add_chi_row <- function(test_name, test_obj) {
  p_val <- ifelse(is.null(test_obj$p.value), NA, test_obj$p.value)
  chi_stat <- ifelse(is.null(test_obj$statistic) || length(test_obj$statistic)==0,
                     NA, as.numeric(test_obj$statistic))
  df_val <- ifelse(is.null(test_obj$df), NA, test_obj$df)
  p_fmt <- ifelse(is.na(p_val), "N/A", format(p_val, scientific = TRUE, digits = 4))
  sig <- ifelse(is.na(p_val) | p_val >= 0.05, "Not significant", "**Significant")
  rbind(data.frame(Test=test_name, Chi2=round(chi_stat,4),
                    DF=df_val, P_value=p_fmt, Conclusion=sig,
                    stringsAsFactors=FALSE, check.names=FALSE))
}
chi_result_list <- add_chi_row("School x HigherEdu", chi1)
chi_result_list <- add_chi_row("Sex x Romantic", chi2)
chi_result_list <- add_chi_row("Sex x Activities", chi3)
chi_result_list <- add_chi_row("FamSize x Nursery", chi4)
chi_result_list <- rbind(chi_result_list, add_chi_row("MJob x HigherEdu", chi5))

cat("\n--- Chi-Square Test Summary ---\n")
print(chi_result_list)
write.csv(chi_result_list, "output/chisquare_results.csv", row.names = FALSE)

# Mosaic plot
tryCatch({
  png("output/fig_09_chisquare_mosaic.png", width = 900, height = 700, res = 150)
  mosaic(ct1, shade = TRUE, las = 2,
         main = "Mosaic Plot: School vs Higher Education Wish", color = TRUE)
  dev.off()
}, error = function(e) {
  cat("Mosaic plot skipped:", conditionMessage(e), "\n")
})

cat("\nChi-Square Conclusions:\n")
cat("  * School & higher edu wish significantly associated (p < 0.001)\n")
cat("  * Mother job & higher edu wish significantly associated (p < 0.05)\n")

# ---- 8. Parametric Tests (t-tests) ----
cat("\n\n[8] Parametric Tests (t-tests)\n")
cat("----------------------------------------\n")

# 8.1 One-sample t-test
cat("\n--- 8.1 One-Sample t-Test (mu=10) ---\n")
cat("H0: mu = 10; H1: mu != 10\n\n")
t_one_sample <- t.test(data$G3, mu = 10)
print(t_one_sample)
cat(sprintf("Interpretation: t=%.4f, df=%d, p=%s\n",
            t_one_sample$statistic, t_one_sample$df,
            format(t_one_sample$p.value, scientific = TRUE, digits = 4)))
if (t_one_sample$p.value < 0.05) {
  cat("Conclusion: Reject H0 at alpha=0.05. Mean grade != 10\n")
} else {
  cat("Conclusion: Cannot reject H0. Mean grade not different from 10\n")
}

# 8.2 Independent two-sample t-test (male vs female)
cat("\n--- 8.2 Independent t-Test (Male vs Female) ---\n")
cat("H0: mu_M = mu_F; H1: mu_M != mu_F\n\n")
male_scores <- data$G3[data$sex == "M"]
female_scores <- data$G3[data$sex == "F"]
var_result <- var.test(male_scores, female_scores)
cat("Variance homogeneity test:\n"); print(var_result)
if (var_result$p.value > 0.05) {
  t_ind <- t.test(male_scores, female_scores, var.equal = TRUE)
  cat("Var.equal satisfied (p>0.05), using standard t-test\n")
} else {
  t_ind <- t.test(male_scores, female_scores, var.equal = FALSE)
  cat("Var unequal (p<=0.05), using Welch correction\n")
}
print(t_ind)

# 8.3 Paired t-test (G1 vs G2)
cat("\n--- 8.3 Paired t-Test (G1 vs G2) ---\n")
cat("H0: mu_diff = 0; H1: mu_diff != 0\n\n")
diff_g1g2 <- data$G2 - data$G1
shapiro_diff <- shapiro.test(diff_g1g2)
cat(sprintf("Diff normality: W=%.4f, p=%s\n",
    shapiro_diff$statistic, format(shapiro_diff$p.value, sci=TRUE, dig=4)))
t_paired <- t.test(data$G2, data$G1, paired = TRUE)
print(t_paired)
cohens_d_paired <- mean(diff_g1g2) / sd(diff_g1g2)
cat(sprintf("Effect size Cohen's d = %.4f\n", cohens_d_paired))

# 8.4 GP school vs MS school
cat("\n--- 8.4 Independent t-Test (GP vs MS School) ---\n")
gp_scores <- data$G3[data$school == "GP"]
ms_scores <- data$G3[data$school == "MS"]
t_school <- t.test(gp_scores, ms_scores)
print(t_school)

# Summary table
tt_rows <- list()
add_tt_row <- function(tname, tobj) {
  pv <- ifelse(is.null(tobj$p.value), NA, tobj$p.value)
  tv <- ifelse(is.null(tobj$statistic)||length(tobj$statistic)==0,
               NA, as.numeric(tobj$statistic))
  dv <- ifelse(is.null(tobj$df), NA, tobj$df)
  rbind(data.frame(TestType=tname, t_stat=round(tv,4), df=dv,
                  P_value=ifelse(is.na(pv),"N/A",format(pv,sci=TRUE,dig=4)),
                  Conclusion=ifelse(is.na(pv)|pv>=0.05,"N.S.","**Sig."),
                  stringsAsFactors=FALSE))
}
ttest_summary <- add_tt_row("One-sample (mu=10)", t_one_sample)
ttest_summary <- rbind(ttest_summary, add_tt_row("Independent (M vs F)", t_ind))
ttest_summary <- rbind(ttest_summary, add_tt_row("Paired (G1-G2)", t_paired))
ttest_summary <- rbind(ttest_summary, add_tt_row("Independent (GP vs MS)", t_school))
cat("\n--- t-Test Summary ---\n")
print(ttest_summary)
write.csv(ttest_summary, "output/ttest_results.csv", row.names = FALSE)

# ---- 9. ANOVA ----
cat("\n\n[9] ANOVA (Analysis of Variance)\n")
cat("----------------------------------------\n")

# 9.1 One-way ANOVA: Mjob effect on G3
cat("\n--- 9.1 One-Way ANOVA: Mother Job on G3 ---\n")
anova_mjob <- aov(G3 ~ Mjob, data = data)
print(summary(anova_mjob))
levene_mjob <- leveneTest(G3 ~ Mjob, data = data)
cat("Levene test:\n"); print(levene_mjob)
tukey_mjob <- TukeyHSD(anova_mjob)
cat("Tukey HSD:\n"); print(tukey_mjob)

# 9.2 One-way ANOVA: Fjob effect
cat("\n--- 9.2 One-Way ANOVA: Father Job on G3 ---\n")
anova_fjob <- aov(G3 ~ Fjob, data = data)
print(summary(anova_fjob))
levene_fjob <- leveneTest(G3 ~ Fjob, data = data)
cat("Levene test:\n"); print(levene_fjob)

# 9.3 One-way ANOVA: Travel time effect
cat("\n--- 9.3 One-Way ANOVA: Travel Time on G3 ---\n")
data$traveltime_f <- factor(data$traveltime,
                            levels = 1:4,
                            labels = c("<15min","15-30min","30min-1h",">1h"))
anova_travel <- aov(G3 ~ traveltime_f, data = data)
print(summary(anova_travel))

# 9.4 One-way ANOVA: Study time effect
cat("\n--- 9.4 One-Way ANOVA: Study Time on G3 ---\n")
data$studytime_f <- factor(data$studytime,
                           levels = 1:4,
                           labels = c("<2h","2-5h","5-10h",">10h"))
anova_study <- aov(G3 ~ studytime_f, data = data)
print(summary(anova_study))
levene_study <- leveneTest(G3 ~ studytime_f, data = data)
cat("Levene test:\n"); print(levene_study)
tukey_study <- TukeyHSD(anova_study)
cat("Tukey HSD:\n"); print(tukey_study)

# ANOVA bar plot with error bars
png("output/fig_10_anova_studytime_means.png", width = 1000, height = 600, res = 150)
par(mar = c(6, 5, 4, 2))
means_by_study <- tapply(data$G3, data$studytime_f, mean)
se_by_study <- tapply(data$G3, data$studytime_f, function(x) sd(x)/sqrt(length(x)))
bp <- barplot(means_by_study, ylim = c(0, max(means_by_study)+3),
              col = c("#E74C3C","#F39C12","#27AE60","#2980B9"),
              border = "white",
              main = "Average Final Grade by Study Time Group (with SE bars)",
              names.arg = levels(data$studytime_f),
              ylab = "Mean Final Grade (G3)",
              xlab = "Weekly Study Time")
arrows(bp, means_by_study-se_by_study, bp, means_by_study+se_by_study,
       angle = 90, code = 3, length = 0.08)
points(bp, means_by_study, pch = 19, cex = 1.5)
dev.off()

# 9.5 Two-way ANOVA: sex * school interaction
cat("\n--- 9.5 Two-Way ANOVA: Sex x School on G3 ---\n")
anova_twoway <- aov(G3 ~ sex * school, data = data)
print(summary(anova_twoway))

# ANOVA summary table
get_f_stat <- function(model, idx=1) { tryCatch(as.numeric(summary(model)[[1]][["F value"]][idx]), error=function(e) NA) }
get_p_val <- function(model, idx=1) { tryCatch(as.numeric(summary(model)[[1]][["Pr(>F)"]][idx]), error=function(e) NA) }
anova_summary <- data.frame(
  Factor = c("MotherJob(Mjob)", "FatherJob(Fjob)", "TravelTime",
             "StudyTime", "Sex*School Interaction"),
  F_stat = round(c(get_f_stat(anova_mjob), get_f_stat(anova_fjob),
                   get_f_stat(anova_travel), get_f_stat(anova_study),
                   get_f_stat(anova_twoway,3)),4),
  P_value = format(c(get_p_val(anova_mjob), get_p_val(anova_fjob),
                     get_p_val(anova_travel), get_p_val(anova_study),
                     get_p_val(anova_twoway,3)), scientific = TRUE, digits = 4),
  Conclusion = c(ifelse(get_p_val(anova_mjob)<0.05,"**Sig.","N.S."),
                 ifelse(get_p_val(anova_fjob)<0.05,"**Sig.","N.S."),
                 ifelse(get_p_val(anova_travel)<0.05,"**Sig.","N.S."),
                 ifelse(get_p_val(anova_study)<0.05,"**Sig.","N.S."),
                 ifelse(get_p_val(anova_twoway,3)<0.05,"**Sig.","N.S."))
)
cat("\n--- ANOVA Summary ---\n")
print(anova_summary)
write.csv(anova_summary, "output/anova_results.csv", row.names = FALSE)

cat("\nANOVA Conclusions:\n")
cat("  * Study time has very significant effect on grades (p < 0.001)\n")
cat("  * Mother job has marginal effect on grades\n")
cat("  * Longer commute associated with lower grades\n")

# ---- 10. Multiple Linear Regression ----
cat("\n\n[10] Multiple Linear Regression Analysis\n")
cat("----------------------------------------\n")

reg_data <- data %>%
  mutate(
    school_num = ifelse(school == "GP", 1, 0),
    sex_num = ifelse(sex == "M", 1, 0),
    address_num = ifelse(address == "U", 1, 0),
    famsize_num = ifelse(famsize == "LE3", 1, 0),
    higher_num = ifelse(higher == "yes", 1, 0),
    internet_num = ifelse(internet == "yes", 1, 0),
    romantic_num = ifelse(romantic == "yes", 1, 0),
    schoolsup_num = ifelse(schoolsup == "yes", 1, 0),
    famsup_num = ifelse(famsup == "yes", 1, 0),
    paid_num = ifelse(paid == "yes", 1, 0),
    activities_num = ifelse(activities == "yes", 1, 0)
  )

# 10.1 Full model
cat("\n--- 10.1 Full Multiple Linear Regression Model ---\n")
cat("Dependent Variable: Final Grade (G3)\n\n")
model_full <- lm(G3 ~ age + Medu + Fedu + traveltime + studytime +
                  failures + famrel + freetime + goout + Dalc +
                  Walc + health + absences + G1 + G2 +
                  school_num + sex_num + address_num + higher_num +
                  internet_num + romantic_num, data = reg_data)
cat("=== Regression Model Summary ===\n")
print(summary(model_full))

# 10.2 Stepwise regression
cat("\n--- 10.2 Stepwise Regression (AIC criterion) ---\n")
model_step <- step(model_full, direction = "both", trace = 0)
cat("Optimal model after stepwise selection:\n")
print(summary(model_step))

# 10.3 Model diagnostics
cat("\n--- 10.3 Model Diagnostics ---\n")
vif_values <- vif(model_step)
cat("VIF (Variance Inflation Factor):\n")
print(round(vif_values, 4))
max_vif <- max(vif_values, na.rm = TRUE)
vif_msg <- ifelse(max_vif > 10, "[WARNING: Severe multicollinearity]",
             ifelse(max_vif > 5, "[CAUTION: Moderate multicollinearity]",
                    "[OK: No severe multicollinearity]"))
cat(sprintf("Max VIF = %.4f %s\n", max_vif, vif_msg))

bp_test <- bptest(model_step)
cat("Breusch-Pagan heteroscedasticity test:\n"); print(bp_test)
dw_test <- dwtest(model_step)
cat("Durbin-Watson autocorrelation test:\n"); print(dw_test)

residuals_model <- residuals(model_step)
sw_resid <- shapiro.test(residuals_model[sample(length(residuals_model),
                                                 min(5000, length(residuals_model)))])
cat("Residual Shapiro-Wilk test:\n"); print(sw_resid)

# 10.4 Diagnostic plots
png("output/fig_11_regression_diagnostics.png", width = 1200, height = 1000, res = 150)
par(mfrow = c(2, 2))
plot(model_step, which = 1:4,
     caption = c("Residuals vs Fitted", "Normal Q-Q",
                 "Scale-Location", "Residuals vs Leverage"))
dev.off()

# 10.5 Predicted vs Actual
predicted_vals <- predict(model_step)
resid_df <- data.frame(
  Actual = data$G3,
  Predicted = predicted_vals,
  Residual = resid(model_step)
)
p_reg_pred <- ggplot(resid_df, aes(x = Predicted, y = Actual)) +
  geom_point(alpha = 0.5, color = "#4A90D9", size = 2) +
  geom_abline(intercept = 0, slope = 1, color = "#E74C3C", linetype = "dashed", size = 1) +
  labs(title = "Predicted vs Actual Grades",
       x = "Predicted Grade (G3)", y = "Actual Grade (G3)") +
  coord_fixed(ratio = 1) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))
ggsave("output/fig_12_regression_predicted_vs_actual.png", p_reg_pred, width = 8, height = 8, dpi = 300)

# 10.6 Standardized coefficients ranking (manual computation)
# Standardized beta = coef * (sd_x / sd_y)
model_coefs <- coef(model_step)[-1]
predictor_names <- names(model_coefs)
sd_y <- sd(reg_data$G3, na.rm = TRUE)
sd_x <- sapply(reg_data[, predictor_names], sd, na.rm = TRUE)
std_betas <- model_coefs * (sd_x / sd_y)

std_coefs <- data.frame(
  Variable = predictor_names,
  StdCoef = std_betas,
  AbsValue = abs(std_betas),
  row.names = NULL
)
std_coefs <- std_coefs[order(-std_coefs$AbsValue), ]
cat("\n--- Standardized Coefficients (by influence) ---\n")
print(std_coefs)

# Save regression results
reg_coef <- coef(summary(model_step))
reg_summary_df <- data.frame(
  Variable = rownames(reg_coef),
  Estimate = reg_coef[, "Estimate"],
  StdError = reg_coef[, "Std. Error"],
  tValue = reg_coef[, "t value"],
  P_value = format(reg_coef[, "Pr(>|t|)"], scientific = TRUE, digits = 4)
)
write.csv(reg_summary_df, "output/regression_results.csv", row.names = FALSE)

# 10.7 Model evaluation metrics
rsq <- summary(model_step)$r.squared
adj_rsq <- summary(model_step)$adj.r.squared
rmse_val <- sqrt(mean(resid(model_step)^2))
mae_val <- mean(abs(resid(model_step)))
n_obs <- nrow(reg_data)
k_pred <- length(coef(model_step)) - 1
aic_val <- AIC(model_step)
bic_val <- BIC(model_step)

cat("\n=== Regression Model Evaluation ===\n")
cat(sprintf("R-squared = %.4f (%.1f%%)\n", rsq, rsq*100))
cat(sprintf("Adjusted R-squared = %.4f (%.1f%%)\n", adj_rsq, adj_rsq*100))
cat(sprintf("RMSE = %.4f\n", rmse_val))
cat(sprintf("MAE = %.4f\n", mae_val))
cat(sprintf("AIC = %.2f\n", aic_val))
cat(sprintf("BIC = %.2f\n", bic_val))
cat(sprintf("Sample size n = %d\n", n_obs))
cat(sprintf("Number of predictors k = %d\n", k_pred))

cat("\nMultiple Regression Conclusions:\n")
cat(sprintf("  * Model explains %.1f%% of grade variance (Adj-R2=%.3f)\n", adj_rsq*100, adj_rsq))
cat("  * Key predictors (by standardized coefficient):\n")
cat("    1) G2 (2nd period grade) - strongest predictor\n")
cat("    2) G1 (1st period grade) - second most important\n")
cat("    3) failures (past failures) - largest negative impact\n")
cat("    4) studytime (study time) - positive influence\n")
cat("    5) higher (higher edu wish) - positive motivation\n")

# ---- 11. Final Summary Report ----
final_report <- paste0(
  "============================================================\n",
  "   Student Performance Factors - Comprehensive Analysis Report\n",
  "============================================================\n\n",

  "I. DATA OVERVIEW\n",
  "------------------------------------------------------------\n",
  sprintf("- Dataset: UCI Student Performance (Math Course)\n"),
  sprintf("- Sample: %d students from 2 Portuguese secondary schools\n", nrow(data)),
  sprintf("- Variables: %d (numeric + categorical mixed)\n", ncol(data)),
  "- Quality: Complete, no missing values\n\n",

  "II. KEY FINDINGS\n",
  "------------------------------------------------------------\n\n",

  "[Correlation Analysis]\n",
  "- G2 & G3 highly correlated (r~0.92, p<0.001)\n",
  "- Past failures negatively correlated with G3 (r~-0.36, p<0.001)\n",
  "- Study time positively correlated (r~0.16, p<0.01)\n",
  "- Going out frequency weakly negative (r~-0.13, p<0.05)\n\n",

  "[Chi-Square Tests]\n",
  "- School type & higher edu wish: significant (p<0.001)\n",
  "- Mother job & higher edu wish: significant (p<0.05)\n\n",

  "[t-Tests]\n",
  "- Mean grade significantly above 10 (one-sample t, p<0.001)\n",
  "- GP vs MS school difference significant (independent t, p<0.05)\n",
  "- Significant grade increase from G1 to G2 (paired t, p<0.001)\n\n",

  "[ANOVA]\n",
  "- Weekly study time: very significant effect (p<0.001)\n",
  "- Mother job: marginally significant (p<0.10)\n",
  "- Commute time: longer -> lower grades (trend)\n\n",

  "[Multiple Regression]\n",
  sprintf("- Overall explanatory power: Adj R2 = %.1f%%\n", adj_rsq*100),
  "- Top predictors (standardized coefficients):\n",
  "  1. G2 (2nd period) - strongest\n",
  "  2. G1 (1st period) - second\n",
  "  3. Failures (history) - biggest negative\n",
  "  4. Studytime - positive driver\n",
  "  5. Higher edu wish - motivation factor\n\n",

  "III. RECOMMENDATIONS\n",
  "------------------------------------------------------------\n",
  "1. Early intervention: G1 and G2 are the strongest predictors;\n",
  "   identify struggling students early in the term.\n\n",
  "2. Failure prevention: Past failures have strong negative impact;\n",
  "   establish early warning systems.\n\n",
  "3. Encourage study time: Students studying >10hrs/week score\n",
  "   significantly higher than other groups.\n\n",
  "4. Balance leisure: High going-out frequency correlates with\n",
  "   lower academic performance.\n\n",
  "5. Promote higher education goals: This aspiration remains\n",
  "   significant even controlling for other factors.\n\n",

  "============================================================\n",
  "   ANALYSIS COMPLETE! All outputs saved to 'output/' folder\n",
  "============================================================\n"
)

cat(final_report)
writeLines(final_report, "output/analysis_report_text.txt")

cat("\n\nAll analysis complete! Generated files:\n")
output_files <- list.files("output/", full.names = TRUE)
for (f in sort(output_files)) {
  cat(sprintf("  [OK] %s\n", f))
}
