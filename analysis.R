# ============================================================
# 1. SETUP
# ============================================================

library(dplyr)
library(emmeans)
library(ggplot2)
library(lme4)
library(tableone)
library(tidyr)

sessionInfo()


# ============================================================
# 2. DATA LOADING
# ============================================================

data <- readRDS("data_analysis_fake.rds")

# Check dataset
str(data)
dim(data)

# Check that column names are unique
stopifnot(!anyDuplicated(names(data)))

# Check sample size
cat("Number of participants:", nrow(data), "\n")
cat("Number of variables:", ncol(data), "\n")

# ============================================================
# 3. DATA PREPARATION
# ============================================================

# Categorical variables

data <- data %>%
  mutate(
    Treatment = factor(
      Treatment,
      levels = c(0, 1),
      labels = c("Control", "Intervention")
    ),
    Diet_type = factor(
      Diet_type,
      levels = c(1, 2, 3),
      labels = c("Morning", "Evening", "Control")
    ),
    Sex = factor(
      Sex,
      levels = c(1, 0),
      labels = c("Male", "Female")
    ),
    Dropout = factor(
      Dropout,
      levels = c(0, 1),
      labels = c("No", "Yes")
    )
  )


# ------------------------------------------------------------
# 3.1. Dataset in long format
# ------------------------------------------------------------

data_long <- data %>%
  pivot_longer(
    cols = matches("_T[01]$"),
    names_to = c(".value", "time"),
    names_pattern = "(.*)_T([01])"
  ) %>%
  mutate(
    time = factor(
      time,
      levels = c("0", "1"),
      labels = c("T0", "T1")
    )
  )


# ------------------------------------------------------------
# 3.2. Dataset excluding control participants
# ------------------------------------------------------------

data_long2 <- data_long %>%
  filter(!is.na(Diet_type), Diet_type != "Control")


# ------------------------------------------------------------
# 3.3. Checks
# ------------------------------------------------------------

cat("\nOriginal dataset:\n")
cat("Participants:", n_distinct(data$ID), "\n")

cat("\nLong dataset:\n")
cat("Observations:", nrow(data_long), "\n")
cat("Participants:", n_distinct(data_long$ID), "\n")

cat("\nParticipants by treatment:\n")
print(table(data$Treatment, useNA = "ifany"))

cat("\nParticipants by diet type:\n")
print(table(data$Diet_type, useNA = "ifany"))

cat("\nObservations by time:\n")
print(table(data_long$time, useNA = "ifany"))


# ============================================================
# 4. TABLE 1: BASELINE DESCRIPTIVE STATISTICS
# ============================================================

vars <- c(
  "Sex",
  "Age",
  "Weight_T0",
  "BMI_T0",
  "Marital_status",
  "Have_children",
  "Education",
  "Smoke",
  "Physical_activity",
  "MEQ_score",
  "Glucose_T0",
  "Cholesterol_T0",
  "HDL_T0",
  "LDL_T0",
  "TG_T0",
  "Energy_food_diary_T0",
  "Carbohydrates_per_food_diary_T0",
  "Proteins_per_food_diary_T0",
  "Lipids_per_food_diary_T0",
  "Cholesterol_food_diary_T0",
  "Saturated_fats_per_food_diary_T0",
  "Fibre_food_diary_T0"
)

vars_cat <- c(
  "Sex",
  "Marital_status",
  "Have_children",
  "Education",
  "Smoke",
  "Physical_activity"
)

tab1 <- CreateTableOne(
  vars = vars,
  factorVars = vars_cat,
  data = data,
  strata = "Treatment",
  includeNA = TRUE,
  addOverall = TRUE
)

print(tab1, missing = TRUE)

tab1_df <- print(
  tab1,
  printToggle = FALSE,
  missing = TRUE
)

write.csv(tab1_df, "Table1.csv")


# ============================================================
# 5. SUPPLEMENTARY TABLE S2:
#    DIFFERENCES BETWEEN COMPLETERS AND NON-COMPLETERS
# ============================================================

group_var <- "Dropout"

vars_cat <- c(
  "Sex",
  "Marital_status",
  "Have_children",
  "Education",
  "Smoke",
  "Physical_activity_frequency"
)

vars_cont <- c(
  "Age",
  "Weight_T0",
  "BMI_T0",
  "Glucose_T0",
  "Cholesterol_T0",
  "HDL_T0",
  "TG_T0",
  "Energy_food_diary_T0",
  "Carbohydrates_per_food_diary_T0",
  "Proteins_per_food_diary_T0",
  "Lipids_per_food_diary_T0",
  "Cholesterol_food_diary_T0",
  "Saturated_fats_per_food_diary_T0",
  "Fibre_food_diary_T0"
)

tab1 <- CreateTableOne(
  vars = c(vars_cont, vars_cat),
  factorVars = vars_cat,
  data = data,
  strata = group_var,
  includeNA = TRUE,
  addOverall = TRUE
)

print(tab1, missing = TRUE)

tab1_df <- print(
  tab1,
  printToggle = FALSE,
  missing = TRUE
)

write.csv(tab1_df, "TableS2_descriptive.csv")


# ------------------------------------------------------------
# Statistical tests
# ------------------------------------------------------------

data[[group_var]] <- factor(data[[group_var]])

# Fisher or chi-squared test for categorical variables

test_cat <- lapply(vars_cat, function(v) {

  tab <- table(data[[v]], data[[group_var]])

  p <- if (any(tab < 5)) {
    fisher.test(tab)$p.value
  } else {
    chisq.test(tab)$p.value
  }

  data.frame(
    variable = v,
    test = "Chi-square/Fisher",
    p_value = p
  )
})

test_cat <- do.call(rbind, test_cat)


# Mann-Whitney test for numerical variables

test_cont <- lapply(vars_cont, function(v) {

  x <- data[[v]]
  g <- data[[group_var]]

  p <- wilcox.test(x ~ g, exact = FALSE)$p.value

  data.frame(
    variable = v,
    test = "Mann-Whitney",
    p_value = p
  )
})

test_cont <- do.call(rbind, test_cont)


# Combine results

results <- rbind(test_cat, test_cont)

write.csv(
  results,
  "TableS2_raw.csv",
  row.names = FALSE
)

results$p_adj <- p.adjust(
  results$p_value,
  method = "BH"
)

results <- results[order(results$p_adj), ]

write.csv(
  results,
  "TableS2.csv",
  row.names = FALSE
)


# ============================================================
# 6. TABLE S3:
#    BASELINE CHARACTERISTICS OF MORNING AND EVENING
#    CHRONOTYPE PARTICIPANTS IN THE INTERVENTION GROUP
# ============================================================

data_intervention_chronotype <- data %>%
  filter(
    !is.na(Diet_type),
    Diet_type != "Control"
  )

tab1 <- CreateTableOne(
  vars = vars,
  factorVars = vars_cat,
  data = data_intervention_chronotype,
  strata = "Diet_type",
  includeNA = TRUE,
  addOverall = TRUE
)

print(tab1, missing = TRUE)

tab1_df <- print(
  tab1,
  printToggle = FALSE,
  missing = TRUE
)

write.csv(tab1_df, "TableS3.csv")

# ============================================================
# 7. LINEAR MIXED MODELS FOR PRIMARY AND SECONDARY OUTCOMES
# ============================================================


# ------------------------------------------------------------
# 7.1. Function to run linear mixed models
# ------------------------------------------------------------

run_lmm_outcome <- function(outcome,
                            group_var = "Treatment",
                            y_label,
                            file_stub,
                            data = data_long) {

  # Dynamic formula
  form <- as.formula(
    paste0(
      outcome,
      " ~ ", group_var,
      " * time + Age + Sex + Caloriereduction_perc + (1 | ID)"
    )
  )

  # Fit model
  fit <- lmer(form, data = data, REML = FALSE)

  # Coefficients and confidence intervals
  est <- summary(fit)$coefficients
  ci <- confint(fit, parm = "beta_", method = "profile")

  results <- data.frame(
    Coefficient = rownames(est),
    Estimate = est[, "Estimate"],
    CI_low = ci[, 1],
    CI_high = ci[, 2],
    row.names = NULL
  )

  write.csv(
    results,
    paste0(file_stub, ".csv"),
    row.names = FALSE
  )

  # Estimated marginal means
  emm <- emmeans(
    fit,
    as.formula(paste0("~ ", group_var, " * time"))
  )

  emm_df <- as.data.frame(emm)

  # Numerical labels
  emm_df$Label_emmean <- sprintf("%.2f", emm_df$emmean)
  emm_df$Label_low <- sprintf("%.2f", emm_df$lower.CL)
  emm_df$Label_up <- sprintf("%.2f", emm_df$upper.CL)

  # Plot
  p <- ggplot(
    emm_df,
    aes(
      x = time,
      y = emmean,
      group = .data[[group_var]],
      color = .data[[group_var]]
    )
  ) +
    geom_line(linewidth = 1) +
    geom_point(size = 3) +
    geom_errorbar(
      aes(ymin = lower.CL, ymax = upper.CL),
      width = 0.1
    ) +
    geom_text(
      aes(
        label = Label_emmean,
        hjust = ifelse(
          .data[[group_var]] == levels(.data[[group_var]])[1],
          1.3, -0.3
        )
      ),
      size = 3.5,
      show.legend = FALSE
    ) +
    geom_text(
      aes(
        y = lower.CL,
        label = Label_low,
        hjust = ifelse(
          .data[[group_var]] == levels(.data[[group_var]])[1],
          1.3, -0.3
        )
      ),
      size = 3,
      show.legend = FALSE
    ) +
    geom_text(
      aes(
        y = upper.CL,
        label = Label_up,
        hjust = ifelse(
          .data[[group_var]] == levels(.data[[group_var]])[1],
          1.3, -0.3
        )
      ),
      size = 3,
      show.legend = FALSE
    ) +
    labs(
      x = "Time",
      y = y_label
    ) +
    theme_minimal(base_size = 14) +
    theme(
      panel.grid = element_blank(),
      axis.line = element_line(color = "black"),
      axis.ticks = element_line(color = "black")
    )

  # Colors according to grouping variable
  if (group_var == "Treatment") {

    p <- p +
      scale_color_manual(
        values = c(
          "Control" = "turquoise3",
          "Intervention" = "grey40"
        )
      )

  } else {

    p <- p +
      scale_color_manual(
        values = c(
          "Evening" = "yellow4",
          "Morning" = "violetred2"
        )
      )
  }

  ggsave(
    paste0(file_stub, "_emms.png"),
    plot = p,
    width = 6,
    height = 4,
    dpi = 600
  )

  return(list(
    model = fit,
    emm_model = emm,
    emm_df = emm_df,
    table = results
  ))
}


# ------------------------------------------------------------
# 7.2. Table 2: Primary and secondary outcomes
#      Weight, BMI and Fat mass
# ------------------------------------------------------------

# Weight
results_weight <- run_lmm_outcome(
  outcome = "Weight",
  group_var = "Treatment",
  y_label = "Weight (kg)",
  file_stub = "Weight"
)

chg_within <- contrast(
  results_weight$emm_model,
  method = "revpairwise",
  by = "Treatment"
)

summary(chg_within, infer = TRUE)

eff <- contrast(
  results_weight$emm_model,
  interaction = "revpairwise"
)

summary(eff, infer = TRUE)

p_weight <- summary(eff)$p.value


# BMI
results_BMI <- run_lmm_outcome(
  outcome = "BMI",
  group_var = "Treatment",
  y_label = expression(BMI ~ (kg/m^2)),
  file_stub = "BMI"
)

chg_within <- contrast(
  results_BMI$emm_model,
  method = "revpairwise",
  by = "Treatment"
)

summary(chg_within, infer = TRUE)

eff <- contrast(
  results_BMI$emm_model,
  interaction = "revpairwise"
)

summary(eff, infer = TRUE)

p_BMI <- summary(eff)$p.value


# Fat mass
results_FMkg <- run_lmm_outcome(
  outcome = "FMkg",
  group_var = "Treatment",
  y_label = "Fat mass (kg)",
  file_stub = "FMkg"
)

chg_within <- contrast(
  results_FMkg$emm_model,
  method = "revpairwise",
  by = "Treatment"
)

summary(chg_within, infer = TRUE)

eff <- contrast(
  results_FMkg$emm_model,
  interaction = "revpairwise"
)

summary(eff, infer = TRUE)

p_fat_mass <- summary(eff)$p.value


# ------------------------------------------------------------
# 7.3. Benjamini-Hochberg correction
# ------------------------------------------------------------

p_raw <- c(
  weight = p_weight,
  BMI = p_BMI,
  fat_mass = p_fat_mass
)

p_adj <- p.adjust(
  p_raw,
  method = "BH"
)

results <- data.frame(
  Outcome = names(p_raw),
  p_raw = as.numeric(p_raw),
  p_adjusted_BH = as.numeric(p_adj)
)


# ------------------------------------------------------------
# 7.4. Table S5: Morning vs Evening chronotype
# ------------------------------------------------------------

# data_long2 was already created in Section 3.2

# Weight
results_weight <- run_lmm_outcome(
  outcome = "Weight",
  group_var = "Diet_type",
  y_label = "Weight (kg)",
  file_stub = "Weight_chrono",
  data = data_long2
)

chg_within <- contrast(
  results_weight$emm_model,
  method = "revpairwise",
  by = "Diet_type"
)

summary(chg_within, infer = TRUE)

eff <- contrast(
  results_weight$emm_model,
  interaction = "revpairwise"
)

summary(eff, infer = TRUE)


# BMI
results_BMI <- run_lmm_outcome(
  outcome = "BMI",
  group_var = "Diet_type",
  y_label = expression(BMI ~ (kg/m^2)),
  file_stub = "BMI_chrono",
  data = data_long2
)

chg_within <- contrast(
  results_BMI$emm_model,
  method = "revpairwise",
  by = "Diet_type"
)

summary(chg_within, infer = TRUE)

eff <- contrast(
  results_BMI$emm_model,
  interaction = "revpairwise"
)

summary(eff, infer = TRUE)


# Fat mass
results_FMkg <- run_lmm_outcome(
  outcome = "FMkg",
  group_var = "Diet_type",
  y_label = "Fat mass (kg)",
  file_stub = "FM_chrono",
  data = data_long2
)

chg_within <- contrast(
  results_FMkg$emm_model,
  method = "revpairwise",
  by = "Diet_type"
)

summary(chg_within, infer = TRUE)

eff <- contrast(
  results_FMkg$emm_model,
  interaction = "revpairwise"
)

summary(eff, infer = TRUE)

# ============================================================
# 8. BIOCHEMICAL AND INFLAMMATORY OUTCOMES
# ============================================================

# ------------------------------------------------------------
# 8.1. Table S4: dietary intake changes
# ------------------------------------------------------------
vars_dietary <- c(
  "ΔEnergyintake",
  "Caloriereduction_perc",
  "ΔCarbohydrates",
  "ΔProteins",
  "ΔLipids",
  "ΔCholesterol_intake",
  "ΔSaturatedfats",
  "ΔFibre"
)

# Overall comparison: Control vs Intervention
tab_S4 <- CreateTableOne(
  vars = vars_dietary,
  data = data,
  strata = "Treatment",
  includeNA = TRUE,
  addOverall = TRUE
)

print(tab_S4, missing = TRUE)

tab_S4_df <- print(
  tab_S4,
  printToggle = FALSE,
  missing = TRUE,
  showAllLevels = TRUE
)

write.csv(tab_S4_df, "TableS4.csv")


# Morning vs Evening: intervention participants only
data_intervention <- data %>%
  filter(Treatment == "Intervention")

tab_S4_intervention <- CreateTableOne(
  vars = vars_dietary,
  data = data_intervention,
  strata = "Diet_type",
  includeNA = TRUE,
  addOverall = TRUE
)

print(tab_S4_intervention, missing = TRUE)

tab_S4_intervention_df <- print(
  tab_S4_intervention,
  printToggle = FALSE,
  missing = TRUE,
  showAllLevels = TRUE
)

write.csv(
  tab_S4_intervention_df,
  "TableS4_intervention.csv"
)

# ------------------------------------------------------------
# 8.2. Function for biochemical and inflammatory LMMs
# ------------------------------------------------------------
run_lmm_outcome_biochemical <- function(outcome,
                                        group_var = "Treatment",
                                        y_label,
                                        file_stub,
                                        data = data_long) {

  # Dynamic formula
  form <- as.formula(
    paste0(
      outcome,
      " ~ ", group_var,
      " * time + Age + Sex + Weight + Caloriereduction_perc + (1 | ID)"
    )
  )

  # Fit model
  fit <- lmer(form, data = data, REML = FALSE)

  # Coefficients and confidence intervals
  est <- summary(fit)$coefficients
  ci <- confint(fit, parm = "beta_", method = "profile")

  results <- data.frame(
    Coefficient = rownames(est),
    Estimate = est[, "Estimate"],
    CI_low = ci[, 1],
    CI_high = ci[, 2],
    row.names = NULL
  )

  write.csv(
    results,
    paste0(file_stub, ".csv"),
    row.names = FALSE
  )

  # Estimated marginal means
  emm <- emmeans(
    fit,
    as.formula(paste0("~ ", group_var, " * time"))
  )

  emm_df <- as.data.frame(emm)

  # Plot
  p <- ggplot(
    emm_df,
    aes(
      x = time,
      y = emmean,
      group = .data[[group_var]],
      color = .data[[group_var]]
    )
  ) +
    geom_line(linewidth = 1) +
    geom_point(size = 3) +
    labs(
      x = "Time",
      y = y_label
    ) +
    theme_minimal(base_size = 14)

  ggsave(
    paste0(file_stub, "_emms.png"),
    plot = p,
    width = 6,
    height = 4,
    dpi = 300
  )

  return(list(
    model = fit,
    emm_model = emm,
    emm_df = emm_df,
    table = results
  ))
}

# ------------------------------------------------------------
# 8.3. Outcomes to be analysed
# ------------------------------------------------------------
biochemical_outcomes <- list(

  list(outcome = "Glucose",
       label = "Glucose (mg/dl)",
       stub = "Glucose"),

  list(outcome = "Cholesterol",
       label = "Total cholesterol (mg/dL)",
       stub = "Cholesterol"),

  list(outcome = "HDL",
       label = "HDL-cholesterol (mg/dL)",
       stub = "HDL-cholesterol"),

  list(outcome = "LDL",
       label = "LDL-cholesterol (mg/dL)",
       stub = "LDL-cholesterol"),

  list(outcome = "TG",
       label = "Triglycerides (mg/dL)",
       stub = "Triglycerides"),

  list(outcome = "ALT",
       label = "ALT (U/L)",
       stub = "ALT"),

  list(outcome = "AST",
       label = "AST (U/L)",
       stub = "AST"),

  list(outcome = "GammaGT",
       label = "Gamma-GT (U/L)",
       stub = "Gamma-GT"),

  list(outcome = "Folate",
       label = "Folate (ng/ml)",
       stub = "Folate"),

  list(outcome = "VitB12",
       label = "Vitamin B12 (pg/ml)",
       stub = "Vitamin-B12"),

  list(outcome = "Ferritin",
       label = "Ferritin (ng/ml)",
       stub = "Ferritin"),

  list(outcome = "Iron",
       label = "Iron (μg/dl)",
       stub = "Iron"),

  list(outcome = "Sodium",
       label = "Sodium (mEq/L)",
       stub = "Sodium"),

  list(outcome = "Potassium",
       label = "Potassium (mEq/L)",
       stub = "Potassium"),

  list(outcome = "Calcium",
       label = "Calcium (mEq/L)",
       stub = "Calcium"),

  list(outcome = "Magnesium",
       label = "Magnesium (mEq/L)",
       stub = "Magnesium"),

  list(outcome = "Uric_acid",
       label = "Uric acid (mg/dl)",
       stub = "Uric_acid"),

  list(outcome = "Creatinin",
       label = "Creatinine (mg/dl)",
       stub = "Creatinine")
)


inflammatory_outcomes <- list(

  list(outcome = "IL1ra",
       label = "Interleukin-1ra (pg/ml)",
       stub = "Interleukin-1ra"),

  list(outcome = "IL1beta",
       label = "Interleukin-1beta (pg/ml)",
       stub = "Interleukin-1beta"),

  list(outcome = "IL2",
       label = "Interleukin-2 (pg/ml)",
       stub = "Interleukin-2"),

  list(outcome = "IL6",
       label = "Interleukin-6 (pg/ml)",
       stub = "Interleukin-6"),

  list(outcome = "IL8",
       label = "Interleukin-8 (pg/ml)",
       stub = "Interleukin-8"),

  list(outcome = "IL10",
       label = "Interleukin-10 (pg/ml)",
       stub = "Interleukin-10"),

  list(outcome = "IL12",
       label = "Interleukin-12 (pg/ml)",
       stub = "Interleukin-12"),

  list(outcome = "MIP1alpha",
       label = "MIP-1 alpha (pg/ml)",
       stub = "MIP-1 alpha"),

  list(outcome = "VEGF",
       label = "VEGF (pg/ml)",
       stub = "VEGF"),

  list(outcome = "TNFalpha",
       label = "TNF-alpha (pg/ml)",
       stub = "TNF-alpha"),

  list(outcome = "VCAM",
       label = "VCAM-1 (pg/ml)",
       stub = "VCAM-1"),

  list(outcome = "ICAM",
       label = "ICAM (pg/ml)",
       stub = "ICAM")
)

# ------------------------------------------------------------
# 8.4. Table 3: Control vs Intervention
#      Biochemical and inflammatory outcomes
# ------------------------------------------------------------
run_outcome_set <- function(outcomes,
                            group_var,
                            data,
                            suffix = "") {

  model_results <- list()

  for (spec in outcomes) {

    message("Running model: ", spec$outcome)

    file_stub <- paste0(spec$stub, suffix)

    fit_result <- run_lmm_outcome_biochemical(
      outcome = spec$outcome,
      group_var = group_var,
      y_label = spec$label,
      file_stub = file_stub,
      data = data
    )

    # Within-group changes over time
    chg_within <- contrast(
      fit_result$emm_model,
      method = "revpairwise",
      by = group_var
    )

    # Difference in changes between groups
    eff <- contrast(
      fit_result$emm_model,
      interaction = "revpairwise"
    )

    cat("\n----------------------------------------\n")
    cat("Outcome:", spec$outcome, "\n")
    cat("Within-group comparisons:\n")
    print(summary(chg_within, infer = TRUE))

    cat("Between-group comparison of changes:\n")
    print(summary(eff, infer = TRUE))

    model_results[[spec$outcome]] <- list(
      model = fit_result$model,
      emm_model = fit_result$emm_model,
      emm_df = fit_result$emm_df,
      table = fit_result$table,
      within_group = summary(chg_within, infer = TRUE),
      between_group = summary(eff, infer = TRUE)
    )
  }

  return(model_results)
}


# Biochemical outcomes
results_biochemical <- run_outcome_set(
  outcomes = biochemical_outcomes,
  group_var = "Treatment",
  data = data_long
)


# Inflammatory outcomes
results_inflammatory <- run_outcome_set(
  outcomes = inflammatory_outcomes,
  group_var = "Treatment",
  data = data_long
)
# ------------------------------------------------------------
# 8.5. Supplementary Table S6:
#      Morning vs Evening chronotype
# ------------------------------------------------------------
# Biochemical outcomes
results_biochemical_chrono <- run_outcome_set(
  outcomes = biochemical_outcomes,
  group_var = "Diet_type",
  data = data_long2,
  suffix = "_chrono"
)


# Inflammatory outcomes
results_inflammatory_chrono <- run_outcome_set(
  outcomes = inflammatory_outcomes,
  group_var = "Diet_type",
  data = data_long2,
  suffix = "_chrono"
)
# ------------------------------------------------------------
# 8.6. MEQ analyses
# ------------------------------------------------------------
# Categorize MEQ score:
# 0 = Evening chronotype
# 1 = Morning chronotype

data <- data %>%
  mutate(
    MEQ_score_categorized = factor(
      as.character(MEQ_score_categorized),
      levels = c("0", "1"),
      labels = c("Evening", "Morning")
    )
  )

# Boxplots
boxplot(
  MEQ_score ~ MEQ_score_categorized,
  data = data
)

boxplot(
  MEQ_score ~ Treatment,
  data = data
)


# Distribution of chronotypes by treatment group
ggplot(
  data,
  aes(x = Treatment, fill = MEQ_score_categorized)
) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c(
      "Evening" = "#E69F00",
      "Morning" = "#56B4E9"
    )
  ) +
  labs(
    x = "Intervention group",
    y = "Percentage",
    fill = "MEQ category"
  ) +
  theme_classic()


# Is the proportion of morning-type participants higher
# in the Control group?

tab_MEQ <- table(
  data$Treatment,
  data$MEQ_score_categorized
)

prop.test(
  x = c(
    tab_MEQ["Control", "Morning"],
    tab_MEQ["Intervention", "Morning"]
  ),
  n = c(
    sum(tab_MEQ["Control", ]),
    sum(tab_MEQ["Intervention", ])
  ),
  alternative = "greater",
  correct = FALSE
)


# ------------------------------------------------------------
# 5.7. Linear mixed model with triple interaction
# ------------------------------------------------------------

# ------------------------------------------------------------
# 8.7. Linear mixed model with triple interaction
# ------------------------------------------------------------

data_long <- data_long %>%
  mutate(
    MEQ_score_categorized = factor(
      as.character(MEQ_score_categorized),
      levels = c("0", "1"),
      labels = c("Evening", "Morning")
    )
  )

data_long$MEQ_score_categorized <- relevel(
  data_long$MEQ_score_categorized,
  ref = "Morning"
)

model_MEQ <- lmer(
  Weight ~ Treatment * time * MEQ_score_categorized +
    Age + Sex +
    (1 | ID),
  data = data_long,
  REML = FALSE
)

summary(model_MEQ)

summary(model_MEQ)$coefficients

confint(
  model_MEQ,
  parm = "beta_",
  method = "profile"
)




