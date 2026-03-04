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

# Supplementary Table S2: differences between completers and non-completers
group_var <- "Drop-out (NO=0; YES=1)"

vars_cat  <- c("Sex (Male=1;Female=0)", 
               "Marital status (single/unmarried=0; married/cohabiting=1; separated/divorced/widowed=2)", 
               "Have children (NO=0; YES=1)", 
               "Education (elementary schools/middle schools=1; high school=2; university=3)",
               "Smoke (NO=0; YES=1; Former=2)",
               "Physical activity frequency weekly categorized (sedentary=0; 1-2 times per week=1; >3 times per week=2)",
               "Body Mass Index T0 categorized (overweight 25-29.9=1; obese >30=2)")
vars_cont <- c("Age", 
               "Weight_T0", 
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
               "Fibre_food_diary_T0",
               "Atherogenicity_index_T0")

tab1 <- CreateTableOne(vars=c(vars_cont, vars_cat), 
                       factorVars = vars_cat,
                       data=data,
                       strata = group_var,
                       includeNA = TRUE,
                       addOverall = TRUE)
print(tab1, missing = TRUE)
tab1_df <- print(tab1, printToggle = FALSE, missing = TRUE)
write.csv(tab1_df, "TableS2_descriptive.csv")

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

data_long <- data_long %>%
  rename(
    Treatment = `Treatment (Control=0; Intervention=1)`,
    Sex = `Sex (Male=1;Female=0)`,
    Diet_type = `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`
  )

data_long$Treatment <- factor(data_long$Treatment, levels = c(0,1),
                              labels = c("Control group","Chrono group"))
data_long$Sex <- factor(data_long$Sex, levels = c(0,1),
                        labels = c("Female","Male"))
data_long$time <- factor(data_long$time, levels = c("T0","T1"))
data_long$Diet_type <- factor(data_long$Diet_type, levels = c(1, 2, 3), 
                              labels = c("Morning","Evening", "Control"))

run_lmm_outcome <- function(outcome,
                            group_var = "Diet_type",
                            y_label,
                            file_stub,
                            data = data_long) {
  
  # Formula dinamica
  form <- as.formula(
    paste0(outcome,
           "~", group_var, "* time + Age + Sex + Caloriereduction_perc + (1 | ID)")
  )
  
  # Fit
  fit <- lmer(form, data = data, REML = FALSE)
  
  # Coefficienti + CI
  est <- summary(fit)$coefficients
  ci  <- confint(fit, parm = "beta_", method = "profile")
  #ci_all <- confint(fit, method = "profile")  # beta_ + theta_ + sigma
  #print(ci_all)
  results <- data.frame(
    Coefficient = rownames(est),
    Estimate = est[, "Estimate"],
    CI_low = ci[,1],
    CI_high = ci[,2],
    row.names = NULL
  )
  
  write.csv(results,
            paste0(file_stub, ".csv"),
            row.names = FALSE)
  
  # EMMs
  emm <- emmeans(fit, as.formula(paste0("~ ", group_var, " * time")))
  emm_df <- as.data.frame(emm)
  
  # Plot
  p <- ggplot(emm_df,
              aes(x = time, y = emmean,
                  group = .data[[group_var]],
                  color = .data[[group_var]])) +
    geom_line(linewidth = 1) +
    geom_point(linewidth = 3) +
    #geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),width = 0.1) +
    labs(
      x = "Time",
      y = y_label
    ) +
    theme_minimal(base_size = 14)
  
  ggsave(paste0(file_stub, "_emms.png"),
         plot = p, width = 6, height = 4, dpi = 300)
  
  return(list(
    model = fit,
    emm_model = emm,
    emm_df = emm_df,
    table = results
  ))
}

results_weight <- run_lmm_outcome("Weight",group_var = "Treatment", y_label="Weight (kg)",file_stub = "Weight",data = data_long)
chg_within <- contrast(results_weight$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_weight$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)

results_BMI <- run_lmm_outcome("BMI", group_var = "Treatment", y_label=expression(BMI~(kg/m^2)),file_stub = "BMI",data = data_long)
chg_within <- contrast(results_BMI$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_BMI$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)

results_FMkg <- run_lmm_outcome("FMkg", group_var = "Treatment", y_label="Fat mass (kg)",file_stub = "FMkg",data = data_long)
chg_within <- contrast(results_FMkg$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_FMkg$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)

# Linear mixed model for primary outcome vs. chronotype
data_long2 <- data_long[data_long$Diet_type != "Control", ]

results_weight <- run_lmm_outcome("Weight",group_var = "Diet_type", y_label="Weight (kg)",file_stub = "Weight_chrono",data = data_long2)
chg_within <- contrast(results_weight$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_weight$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)

results_BMI <- run_lmm_outcome("BMI",group_var = "Diet_type", y_label=expression(BMI~(kg/m^2)),file_stub = "BMI_chrono",data = data_long2)
chg_within <- contrast(results_BMI$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_BMI$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)

results_FMkg <- run_lmm_outcome("FMkg",group_var = "Diet_type", y_label="Fat mass (kg)",file_stub = "FM_chrono",data = data_long2)
chg_within <- contrast(results_FMkg$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_FMkg$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)

# Supplementary Table S3
## Total energy (kcal)
# data$Energy_food_study_diet-data$Energy_food_diary_T0 è uguale alla variabile data$ΔEnergyintake
## Total energy (%)
# Caloriereduction_perc
## Carbohydrate (% of energy)
#data$Carbohydrates_per_study_diet-data$Carbohydrates_per_food_diary_T0 è uguale a data$ΔCarbohydrates
## Protein (% of energy)
#data$Proteins_per_study_diet-data$Proteins_per_food_diary_T0 è uguale a data$ΔProteins
## Total fat (% of energy) 
# ΔLipids
## Total cholesterol (mg) 
# ΔCholesterol_intake
## Saturated fat (% of energy)
#data$Saturated_fats_per_study_diet-data$Saturated_fats_per_food_diary_T0 è uguale a data$ΔSaturatedfats
## Fibre (g)
#data$Fibre_study_diet-data$Fibre_food_diary_T0-data è uguale a ΔFibre

vars <- c("ΔEnergyintake", "Caloriereduction_perc", "ΔCarbohydrates", "ΔProteins", "ΔLipids", "ΔCholesterol_intake", "ΔSaturatedfats", "ΔFibre")
tab1 <- CreateTableOne(vars=vars, 
                       data=data,
                       strata = "Treatment (Control=0; Intervention=1)",
                       includeNA = TRUE,
                       addOverall = TRUE)
print(tab1, missing = TRUE)
tab1_df <- print(tab1, printToggle = FALSE, missing = TRUE, showAllLevels = TRUE)
write.csv(tab1_df, "TableS3.csv")




