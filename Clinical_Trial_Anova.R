# Exercise 2: Clinical Trial Data Analysis
# Author: Hanaa Zbakh

# 1. Data simulation

set.seed(123)

A <- rnorm(20, mean = 3, sd = 8)
B <- rnorm(20, mean = 7, sd = 8)
C <- rnorm(20, mean = 10, sd = 8)
D <- rnorm(20, mean = 12, sd = 8)

# Create a data frame

data <- data.frame(A, B, C, D)

View(data)

# 2. Descriptive statistics

dim(data)

head(data)

summary(data)

# Mean of each treatment group
colMeans(data)

# Standard deviation of each group
sapply(data, sd)

# 3. Data visualization

boxplot(data,
        col = c("skyblue", "lightgreen",
                "orange", "pink"),
        main = "Blood Pressure Reduction by Treatment",
        xlab = "Treatment Group",
        ylab = "Blood Pressure Reduction (mmHg)")

# 4. Data preparation

data_long <- stack(data)

colnames(data_long) <- c("Reduction", "Group")

head(data_long)

View(data_long)

dim(data_long)

# Check normality for each treatment group

lapply(data, shapiro.test)

# Check equality of variances

bartlett.test(Reduction ~ Group, data = data_long)

# 6. One-way ANOVA

model <- aov(Reduction ~ Group, data = data_long)

summary(model)
# Q1: Is the ANOVA statistically significant?

# Yes, the one-way ANOVA is statistically significant
# (F(3,76) = 4.077, p = 0.00969).
# Therefore, we reject the null hypothesis and conclude
# that at least one treatment group mean differs
# significantly from another.

# 7. Pairwise comparisons without adjustment

pairwise.t.test(
  data_long$Reduction,
  data_long$Group,
  p.adjust.method = "none",
  pool.sd = TRUE
)
# Q2: Which pairwise comparisons are significant
# without adjustment?

# The comparisons between groups A and C (p = 0.0058)
# and groups A and D (p = 0.0046) are statistically
# significant at the 0.05 significance level.
# All other comparisons are not statistically significant.

# 8. Pairwise comparisons with Bonferroni correction

pairwise.t.test(
  data_long$Reduction,
  data_long$Group,
  p.adjust.method = "bonferroni",
  pool.sd = TRUE
)
# Q3: Which comparisons remain significant after
# Bonferroni correction?

# The comparisons between groups A and C (p = 0.035)
# and groups A and D (p = 0.028) remain statistically
# significant after Bonferroni correction.

# All other comparisons are not statistically significant.

# 9. Tukey's HSD test

tukey_results <- TukeyHSD(model)

print(tukey_results)
# Visualize Tukey's confidence intervals

plot(tukey_results,
     las = 1,
     col = "steelblue")

# Q4: Which comparisons are significant using Tukey's method?

# Tukey's HSD test shows statistically significant
# differences between groups A and C and groups A and D.

# Their 95% simultaneous confidence intervals do not
# include zero.

# All other pairwise comparisons are not statistically
# significant.

# Q6: Does a significant ANOVA guarantee significant
# pairwise comparisons after adjustment?

# No. A significant ANOVA indicates that not all group
# means are equal.

# However, individual pairwise comparisons may not
# remain significant after multiple testing correction,
# because these corrections control the overall risk
# of Type I error.

# 11. Conclusion

# The one-way ANOVA revealed a statistically significant
# difference among the four treatment groups
# (F(3,76) = 4.077, p = 0.00969).

# Unadjusted pairwise comparisons, Bonferroni correction,
# and Tukey's HSD identified significant differences
# between groups A and C and groups A and D.

# Treatments C and D produced significantly greater
# mean systolic blood pressure reductions than treatment A.

# No other pairwise comparisons were statistically significant.

# These findings are based on simulated clinical trial data
# and do not establish actual clinical efficacy.

print(tukey_results)

# 12. Summary of multiple comparison methods

unadjusted <- pairwise.t.test(
  data_long$Reduction,
  data_long$Group,
  p.adjust.method = "none",
  pool.sd = TRUE
)

bonferroni <- pairwise.t.test(
  data_long$Reduction,
  data_long$Group,
  p.adjust.method = "bonferroni",
  pool.sd = TRUE
)

comparison_results <- data.frame(
  Comparison = rownames(tukey_results$Group),
  Unadjusted = na.omit(as.vector(unadjusted$p.value)),
  Bonferroni = na.omit(as.vector(bonferroni$p.value)),
  Tukey = tukey_results$Group[, "p adj"]
)

comparison_results$Significant <- ifelse(
  comparison_results$Tukey < 0.05,
  "Yes", "No"
)

View(comparison_results)

# Export simulated clinical trial data

write.csv(data,
          "Clinical_Trial_Data.csv",
          row.names = FALSE)

# Export statistical comparison results

write.csv(comparison_results,
          "ANOVA_Comparison_Results.csv",
          row.names = FALSE)
