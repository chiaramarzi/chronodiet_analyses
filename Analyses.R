setwd("/Users/chiaramarzi/Desktop/misc/2025_Dinu/Chronodiet Manuscript/chronodiet_analyses/")

library(dplyr)
library(emmeans)
library(ggplot2)
library(lme4)
library(readxl)
library(tableone)
library(tidyr)

# Data loading
data <- read_excel("../Chronodiet database.xlsx")

# Table 1: baseline descriptive statistics
vars <- c("Sex (Male=1;Female=0)",
          "Age",
          "Weight_T0",
          "BMI_T0",
          "Marital status (single/unmarried=0; married/cohabiting=1; separated/divorced/widowed=2)",
          "Have children (NO=0; YES=1)",
          "Education (elementary schools/middle schools=1; high school=2; university=3)",
          "Smoke (NO=0; YES=1; Former=2)",
          "Physical activity (NO=0; YES=1)",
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

tab1 <- CreateTableOne(vars=vars, 
                       factorVars = c("Sex (Male=1;Female=0)",
                                      "Marital status (single/unmarried=0; married/cohabiting=1; separated/divorced/widowed=2)",
                                      "Have children (NO=0; YES=1)",
                                      "Education (elementary schools/middle schools=1; high school=2; university=3)",
                                      "Smoke (NO=0; YES=1; Former=2)",
                                      "Physical activity (NO=0; YES=1)"),
                       data=data,
                       strata = "Treatment (Control=0; Intervention=1)",
                       includeNA = TRUE,
                       addOverall = TRUE)
print(tab1, missing = TRUE)
tab1_df <- print(tab1, printToggle = FALSE, missing = TRUE)
write.csv(tab1_df, "Table1.csv")

# Supplementary Table S1: differences between completers and non-completers
group_var <- "Drop-out (NO=0; YES=1)"

vars_cat  <- c("Sex (Male=1;Female=0)", 
               "Marital status (single/unmarried=0; married/cohabiting=1; separated/divorced/widowed=2)", 
               "Have children (NO=0; YES=1)", 
               "Education (elementary schools/middle schools=1; high school=2; university=3)",
               "Smoke (NO=0; YES=1; Former=2)",
               "Physical activity (NO=0; YES=1)")
vars_cont <- c("Age", 
               "Weight_T0", 
               "BMI_T0", 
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
               "Saturated_fats_per_food_diary_T0")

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

results <- rbind(test_cat, test_cont)
results$p_adj <- p.adjust(results$p_value, method = "BH")
results <- results[order(results$p_adj), ]
write.csv(results, row.names = FALSE, "TableS2.csv")

# Linear mixed model for primary outcome
data_long <- data %>%
  pivot_longer(
    cols = matches("_T[01]$"),
    names_to = c(".value", "time"),
    names_pattern = "(.*)_T([01])"
  ) %>%
  mutate(
    time = factor(time, levels = c("0","1"), labels = c("T0","T1"))
  )

data_long$`Treatment (Control=0; Intervention=1)` <- as.factor(data_long$`Treatment (Control=0; Intervention=1)`)
data_long$time <- as.factor(data_long$time)
data_long$`Sex (Male=1;Female=0)` <- as.factor(data_long$`Sex (Male=1;Female=0)`)
## 1) weight
fit_lmm <- lmer(Weight ~ `Treatment (Control=0; Intervention=1)` * time + Age + `Sex (Male=1;Female=0)`+ Caloriereduction_perc + (1 | ID),
                data = data_long, REML = FALSE)
summary(fit_lmm)
confint(fit_lmm, parm = "beta_", level = 0.95)

est <- summary(fit_lmm)$coefficients
ci  <- confint(fit_lmm, parm = "beta_", method = "Wald")

results <- data.frame(cbind(
  Coefficent = est[, "Estimate"],
  CI_low  = ci[,1],
  CI_high = ci[,2]
))

write.csv(results, "NewTable2.csv")

emm <- emmeans(fit_lmm, ~ `Treatment (Control=0; Intervention=1)` * time)
emm_df <- as.data.frame(emm)
ggplot(emm_df, aes(x = time, y = emmean,
                   group = as.factor(`Treatment (Control=0; Intervention=1)`), color = `Treatment (Control=0; Intervention=1)`)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1) +
  labs(
    x = "Time",
    y = "Body weight (kg)",
    title = "Change in body weight over time by treatment group"
  ) +
  theme_minimal(base_size = 14)
ggsave("Weight_emms.png")

## 2) BMI
fit_lmm <- lmer(BMI ~ `Treatment (Control=0; Intervention=1)` * time + Age + `Sex (Male=1;Female=0)`+ Caloriereduction_perc + (1 | ID),
                data = data_long, REML = FALSE)
summary(fit_lmm)
confint(fit_lmm, parm = "beta_", level = 0.95)

est <- summary(fit_lmm)$coefficients
ci  <- confint(fit_lmm, parm = "beta_", method = "Wald")

results <- data.frame(cbind(
  Coefficent = est[, "Estimate"],
  CI_low  = ci[,1],
  CI_high = ci[,2]
))

write.csv(results, "NewTable2_BMI.csv")

emm <- emmeans(fit_lmm, ~ `Treatment (Control=0; Intervention=1)` * time)
emm_df <- as.data.frame(emm)
ggplot(emm_df, aes(x = time, y = emmean,
                   group = as.factor(`Treatment (Control=0; Intervention=1)`), color = `Treatment (Control=0; Intervention=1)`)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1) +
  labs(
    x = "Time",
    y = "BMI (kg/m^2)",
    title = "Change in body weight over time by treatment group"
  ) +
  theme_minimal(base_size = 14)
ggsave("Weight_emms_BMI.png")

## 3) Fat mass (%) (FM_perc)
fit_lmm <- lmer(FM_perc ~ `Treatment (Control=0; Intervention=1)` * time + Age + `Sex (Male=1;Female=0)`+ Caloriereduction_perc + (1 | ID),
                data = data_long, REML = FALSE)
summary(fit_lmm)
confint(fit_lmm, parm = "beta_", level = 0.95)

est <- summary(fit_lmm)$coefficients
ci  <- confint(fit_lmm, parm = "beta_", method = "Wald")

results <- data.frame(cbind(
  Coefficent = est[, "Estimate"],
  CI_low  = ci[,1],
  CI_high = ci[,2]
))

write.csv(results, "NewTable2_FM_perc.csv")

emm <- emmeans(fit_lmm, ~ `Treatment (Control=0; Intervention=1)` * time)
emm_df <- as.data.frame(emm)
ggplot(emm_df, aes(x = time, y = emmean,
                   group = as.factor(`Treatment (Control=0; Intervention=1)`), color = `Treatment (Control=0; Intervention=1)`)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1) +
  labs(
    x = "Time",
    y = "Fat mass (%)",
    title = "Change in body weight over time by treatment group"
  ) +
  theme_minimal(base_size = 14)
ggsave("Weight_emms_FM_perc.png")

## 4) Fat mass (kg) (FMkg)
fit_lmm <- lmer(FMkg ~ `Treatment (Control=0; Intervention=1)` * time + Age + `Sex (Male=1;Female=0)`+ Caloriereduction_perc + (1 | ID),
                data = data_long, REML = FALSE)
summary(fit_lmm)
confint(fit_lmm, parm = "beta_", level = 0.95)

est <- summary(fit_lmm)$coefficients
ci  <- confint(fit_lmm, parm = "beta_", method = "Wald")

results <- data.frame(cbind(
  Coefficent = est[, "Estimate"],
  CI_low  = ci[,1],
  CI_high = ci[,2]
))

write.csv(results, "NewTable2_FMkg.csv")

emm <- emmeans(fit_lmm, ~ `Treatment (Control=0; Intervention=1)` * time)
emm_df <- as.data.frame(emm)
ggplot(emm_df, aes(x = time, y = emmean,
                   group = as.factor(`Treatment (Control=0; Intervention=1)`), color = `Treatment (Control=0; Intervention=1)`)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1) +
  labs(
    x = "Time",
    y = "Fat mass (kg)",
    title = "Change in body weight over time by treatment group"
  ) +
  theme_minimal(base_size = 14)
ggsave("Weight_emms_FMkg.png")

# Linear mixed model for primary outcome vs. chronotype
data_long2 <- data_long[data_long$`Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)` != 3, ]
data_long2$`Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)` <- as.factor(data_long2$`Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`)

## 1) Weight
fit_lmm <- lmer(Weight ~ `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)` * time + Age + `Sex (Male=1;Female=0)`+ Caloriereduction_perc + (1 | ID),
                data = data_long2, REML = FALSE)
summary(fit_lmm)
confint(fit_lmm, parm = "beta_", level = 0.95)

est <- summary(fit_lmm)$coefficients
ci  <- confint(fit_lmm, parm = "beta_", method = "Wald")

results <- data.frame(cbind(
  Coefficent = est[, "Estimate"],
  CI_low  = ci[,1],
  CI_high = ci[,2]
))

write.csv(results, "NewSuppTable4_weight.csv")

emm <- emmeans(fit_lmm, ~ `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)` * time)
emm_df <- as.data.frame(emm)
ggplot(emm_df, aes(x = time, y = emmean,
                   group = `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`,
                   color = `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1) +
  labs(
    x = "Time",
    y = "Weight (kg)",
    title = "Change in body weight over time by treatment group"
  ) +
  theme_minimal(base_size = 14)
ggsave("Weight_emms_chrono.png")

## 2) BMI
fit_lmm <- lmer(BMI ~ `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)` * time + Age + `Sex (Male=1;Female=0)`+ Caloriereduction_perc + (1 | ID),
                data = data_long2, REML = FALSE)
summary(fit_lmm)
confint(fit_lmm, parm = "beta_", level = 0.95)

est <- summary(fit_lmm)$coefficients
ci  <- confint(fit_lmm, parm = "beta_", method = "Wald")

results <- data.frame(cbind(
  Coefficent = est[, "Estimate"],
  CI_low  = ci[,1],
  CI_high = ci[,2]
))

write.csv(results, "NewSuppTable4_BMI.csv")

emm <- emmeans(fit_lmm, ~ `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)` * time)
emm_df <- as.data.frame(emm)
ggplot(emm_df, aes(x = time, y = emmean,
                   group = `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`,
                   color = `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1) +
  labs(
    x = "Time",
    y = "BMI",
    title = "Change in body weight over time by treatment group"
  ) +
  theme_minimal(base_size = 14)
ggsave("BMI_emms_chrono.png")

## 3) Fat mass (%)
fit_lmm <- lmer(FM_perc ~ `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)` * time + Age + `Sex (Male=1;Female=0)`+ Caloriereduction_perc + (1 | ID),
                data = data_long2, REML = FALSE)
summary(fit_lmm)
confint(fit_lmm, parm = "beta_", level = 0.95)

est <- summary(fit_lmm)$coefficients
ci  <- confint(fit_lmm, parm = "beta_", method = "Wald")

results <- data.frame(cbind(
  Coefficent = est[, "Estimate"],
  CI_low  = ci[,1],
  CI_high = ci[,2]
))

write.csv(results, "NewSuppTable4_FM_perc.csv")

emm <- emmeans(fit_lmm, ~ `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)` * time)
emm_df <- as.data.frame(emm)
ggplot(emm_df, aes(x = time, y = emmean,
                   group = `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`,
                   color = `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1) +
  labs(
    x = "Time",
    y = "Fat mass (%)",
    title = "Change in body weight over time by treatment group"
  ) +
  theme_minimal(base_size = 14)
ggsave("FM_perc_emms_chrono.png")

## 4) Fat mass (kg)
fit_lmm <- lmer(FMkg ~ `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)` * time + Age + `Sex (Male=1;Female=0)`+ Caloriereduction_perc + (1 | ID),
                data = data_long2, REML = FALSE)
summary(fit_lmm)
confint(fit_lmm, parm = "beta_", level = 0.95)

est <- summary(fit_lmm)$coefficients
ci  <- confint(fit_lmm, parm = "beta_", method = "Wald")

results <- data.frame(cbind(
  Coefficent = est[, "Estimate"],
  CI_low  = ci[,1],
  CI_high = ci[,2]
))

write.csv(results, "NewSuppTable4_FMkg.csv")

emm <- emmeans(fit_lmm, ~ `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)` * time)
emm_df <- as.data.frame(emm)
ggplot(emm_df, aes(x = time, y = emmean,
                   group = `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`,
                   color = `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1) +
  labs(
    x = "Time",
    y = "Fat mass (kg)",
    title = "Change in body weight over time by treatment group"
  ) +
  theme_minimal(base_size = 14)
ggsave("FMkg_emms_chrono.png")

