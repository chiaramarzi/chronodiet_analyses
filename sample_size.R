# ============================================================
# Sample size calculation
# Chronodiet randomized controlled trial
# ============================================================

# Expected between-group difference in mean weight change
# (baseline to week 16), expressed in kg, as in Galindo Munoz, 2020, Clinical Nutrition
delta <- 1

# Assumptions
sd_weight <- 9.6       # Individual SD of body weight (kg) as in Galindo Munoz, 2020, Clinical Nutrition
cor_T0_T1 <- 0.98      # Assumed correlation between T0 and T1
alpha <- 0.05          # Two-sided significance level
target_power <- 0.80   # Statistical power

# Calculate the SD of individual weight change
# Var(T1 - T0) = Var(T1) + Var(T0) - 2 * Cov(T0, T1)
sd_change <- sqrt(
  sd_weight^2 + sd_weight^2 -
    2 * cor_T0_T1 * sd_weight^2
)

# Two-sample t-test sample size calculation
sample_size_result <- power.t.test(
  delta = delta,
  sd = sd_change,
  sig.level = alpha,
  power = target_power,
  type = "two.sample",
  alternative = "two.sided"
)

# Round up to the next integer
n_per_group <- ceiling(sample_size_result$n)
n_total <- 2 * n_per_group

# Display results
cat("SAMPLE SIZE CALCULATION\n")
cat("-----------------------\n")
cat("Expected between-group difference:", delta, "kg\n")
cat("Individual SD of body weight:", sd_weight, "kg\n")
cat("Assumed T0-T1 correlation:", cor_T0_T1, "\n")
cat("SD of individual weight change:", round(sd_change, 3), "kg\n")
cat("Significance level:", alpha, "\n")
cat("Target power:", target_power, "\n\n")

cat("Required sample size per group:", n_per_group, "\n")
cat("Required total sample size:", n_total, "\n")

# Full output from power.t.test()
print(sample_size_result)



