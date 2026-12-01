setwd("/Users/chiaramarzi/Desktop/misc/2025_Dinu/Chronodiet Manuscript/chronodiet_analyses/")

library(dplyr)
library(emmeans)
library(ggplot2)
library(lme4)
library(readxl)
library(tableone)
library(tidyr)

sessionInfo()

# Data loading
data <- read_excel("../Chronodiet database.xlsx")
data <- data %>%
  rename(
    Cholesterol_T1 = Cholesterolo_T1,
    MEQ_score_categorized = `MEQ score categorized (score<51 - evening chronotype=0; score >52 - morning chronotype=1)`
  )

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
               "Physical activity frequency weekly categorized (sedentary=0; 1-2 times per week=1; >3 times per week=2)")
vars_cont <- c("Age", 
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
               "Fibre_food_diary_T0")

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
write.csv(results, row.names = FALSE, "TableS2_raw.csv")
results$p_adj <- p.adjust(results$p_value, method = "BH")
results <- results[order(results$p_adj), ]
write.csv(results, row.names = FALSE, "TableS2.csv")

# Table S3: descriptive baseline characteristics of morning and evenning type of the intervention group
tab1 <- CreateTableOne(vars=vars, 
                       factorVars = c("Sex (Male=1;Female=0)",
                                      "Marital status (single/unmarried=0; married/cohabiting=1; separated/divorced/widowed=2)",
                                      "Have children (NO=0; YES=1)",
                                      "Education (elementary schools/middle schools=1; high school=2; university=3)",
                                      "Smoke (NO=0; YES=1; Former=2)",
                                      "Physical activity (NO=0; YES=1)"),
                       data=data[data$`Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`!=3, ],
                       strata = "Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)",
                       includeNA = TRUE,
                       addOverall = TRUE)
print(tab1, missing = TRUE)
tab1_df <- print(tab1, printToggle = FALSE, missing = TRUE)
write.csv(tab1_df, "TableS3.csv")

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

  results <- data.frame(
    Coefficient = rownames(est),
    Estimate = est[, "Estimate"],
    CI_low = ci[, 1],
    CI_high = ci[, 2],
    row.names = NULL
  )

  write.csv(results,
            paste0(file_stub, ".csv"),
            row.names = FALSE)

  # EMMs
  emm <- emmeans(fit, as.formula(paste0("~ ", group_var, " * time")))
  emm_df <- as.data.frame(emm)

  # Etichette numeriche
  emm_df$Label_emmean <- sprintf("%.2f", emm_df$emmean)
  emm_df$Label_low <- sprintf("%.2f", emm_df$lower.CL)
  emm_df$Label_up <- sprintf("%.2f", emm_df$upper.CL)

  # Plot
  p <- ggplot(emm_df,
              aes(x = time, y = emmean,
                  group = .data[[group_var]],
                  color = .data[[group_var]])) +
    geom_line(linewidth = 1) +
    geom_point(size = 3) +
    geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                  width = 0.1) +
    geom_text(
  aes(label = Label_emmean,
      hjust = ifelse(.data[[group_var]] == "Morning", 1.3, -0.3)),
  size = 3.5,
  show.legend = FALSE
) +
geom_text(
  aes(y = lower.CL, label = Label_low,
      hjust = ifelse(.data[[group_var]] == "Morning", 1.3, -0.3)),
  size = 3,
  show.legend = FALSE
) +
geom_text(
  aes(y = upper.CL, label = Label_up,
      hjust = ifelse(.data[[group_var]] == "Morning", 1.3, -0.3)),
  size = 3,
  show.legend = FALSE
) +
scale_color_manual(
  name = NULL,
  values = c(
    "Evening" = "yellow4",
      "Morning" = "violetred2"
  )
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

  ggsave(paste0(file_stub, "_emms.png"),
         plot = p, width = 6, height = 4, dpi = 600)

  return(list(
    model = fit,
    emm_model = emm,
    emm_df = emm_df,
    table = results
  ))
}

# Table 2: primary and secondary outcomes: Weight, BMI, Fat mass
results_weight <- run_lmm_outcome("Weight",group_var = "Treatment", y_label="Weight (kg)",file_stub = "Weight",data = data_long)
chg_within <- contrast(results_weight$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_weight$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
p_weight <- summary(eff)$p.value

results_BMI <- run_lmm_outcome("BMI", group_var = "Treatment", y_label=expression(BMI~(kg/m^2)),file_stub = "BMI",data = data_long)
chg_within <- contrast(results_BMI$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_BMI$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
p_BMI <- summary(eff)$p.value

results_FMkg <- run_lmm_outcome("FMkg", group_var = "Treatment", y_label="Fat mass (kg)",file_stub = "FMkg",data = data_long)
chg_within <- contrast(results_FMkg$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_FMkg$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
p_fat_mass <- summary(eff)$p.value
# P-value raw dei tre modelli LMM
p_raw <- c(
  weight = p_weight,
  BMI = p_BMI,
  fat_mass = p_fat_mass
)

# Correzione Benjamini-Hochberg
p_adj <- p.adjust(p_raw, method = "BH")

# Tabella dei risultati
results <- data.frame(
  Outcome = names(p_raw),
  p_raw = as.numeric(p_raw),
  p_adjusted_BH = as.numeric(p_adj)
)

# Table S5: linear mixed model for morning vs. evening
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

# Table S4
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
write.csv(tab1_df, "TableS4.csv")

tab1 <- CreateTableOne(vars=vars, 
                       data=data[data$`Treatment (Control=0; Intervention=1)`==1, ],
                       strata = "Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)",
                       includeNA = TRUE,
                       addOverall = TRUE)
print(tab1, missing = TRUE)
tab1_df <- print(tab1, printToggle = FALSE, missing = TRUE, showAllLevels = TRUE)
write.csv(tab1_df, "TableS4_intervention.csv")

# Table 3
run_lmm_outcome_biochemical <- function(outcome,
                            group_var = "Diet_type",
                            y_label,
                            file_stub,
                            data = data_long) {
  
  # Formula dinamica
  form <- as.formula(
    paste0(outcome,
           "~", group_var, "* time + Age + Sex + + Weight + Caloriereduction_perc + (1 | ID)")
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
    geom_point(size = 3) +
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

# Biochemical
## Glucose, mg/dl
results_lmm_bio <- run_lmm_outcome_biochemical("Glucose",group_var = "Treatment", y_label="Glucose (mg/dl)",file_stub = "Glucose",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Total cholesterol, mg/dL
results_lmm_bio <- run_lmm_outcome_biochemical("Cholesterol",group_var = "Treatment", y_label="Total cholesterol (mg/dL)",file_stub = "Cholesterol",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## HDL-cholesterol, mg/dL
results_lmm_bio <- run_lmm_outcome_biochemical("HDL",group_var = "Treatment", y_label="HDL-cholesterol (mg/dL)",file_stub = "HDL-cholesterol",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## LDL-cholesterol, mg/dL
results_lmm_bio <- run_lmm_outcome_biochemical("LDL",group_var = "Treatment", y_label="LDL-cholesterol (mg/dL)",file_stub = "LDL-cholesterol",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Triglycerides, mg/dL
results_lmm_bio <- run_lmm_outcome_biochemical("TG",group_var = "Treatment", y_label="Triglycerides (mg/dL)",file_stub = "Triglycerides",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## ALT, U/L
results_lmm_bio <- run_lmm_outcome_biochemical("ALT",group_var = "Treatment", y_label="ALT (U/L)",file_stub = "ALT",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## AST, U/L
results_lmm_bio <- run_lmm_outcome_biochemical("AST",group_var = "Treatment", y_label="AST (U/L)",file_stub = "AST",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Gamma-GT, U/L
results_lmm_bio <- run_lmm_outcome_biochemical("GammaGT",group_var = "Treatment", y_label="Gamma-GT (U/L)",file_stub = "Gamma-GT",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Folate, ng/ml
results_lmm_bio <- run_lmm_outcome_biochemical("Folate",group_var = "Treatment", y_label="Folate (ng/ml)",file_stub = "Folate",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Vitamin B12, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("VitB12",group_var = "Treatment", y_label="Vitamin B12 (pg/ml)",file_stub = "Vitamin-B12",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Ferritin, ng/ml
results_lmm_bio <- run_lmm_outcome_biochemical("Ferritin",group_var = "Treatment", y_label="Ferritin (ng/ml)",file_stub = "Ferritin",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Iron, μg/dl
results_lmm_bio <- run_lmm_outcome_biochemical("Iron",group_var = "Treatment", y_label="Iron (μg/dl)",file_stub = "Iron",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Sodium, mEq/L
results_lmm_bio <- run_lmm_outcome_biochemical("Sodium",group_var = "Treatment", y_label="Sodium (mEq/L)",file_stub = "Sodium",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Potassium, mEq/L
results_lmm_bio <- run_lmm_outcome_biochemical("Potassium",group_var = "Treatment", y_label="Potassium (mEq/L)",file_stub = "Potassium",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Calcium, mEq/L
results_lmm_bio <- run_lmm_outcome_biochemical("Calcium",group_var = "Treatment", y_label="Calcium (mEq/L)",file_stub = "Calcium",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Magnesium, mEq/L
results_lmm_bio <- run_lmm_outcome_biochemical("Magnesium",group_var = "Treatment", y_label="Magnesium (mEq/L)",file_stub = "Magnesium",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Uric acid, mg/dl
results_lmm_bio <- run_lmm_outcome_biochemical("Uric_acid",group_var = "Treatment", y_label="Uric acid (mg/dl)",file_stub = "Uric_acid",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Creatinine, mg/dl
results_lmm_bio <- run_lmm_outcome_biochemical("Creatinin",group_var = "Treatment", y_label="Creatinine (mg/dl)",file_stub = "Creatinine",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)

# Inflammatory profile
## Interleukin-1ra, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL1ra",group_var = "Treatment", y_label="Interleukin-1ra (pg/ml)",file_stub = "Interleukin-1ra",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-1beta, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL1beta",group_var = "Treatment", y_label="Interleukin-1beta (pg/ml)",file_stub = "Interleukin-1beta",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-2, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL2",group_var = "Treatment", y_label="Interleukin-2 (pg/ml)",file_stub = "Interleukin-2",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-6, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL6",group_var = "Treatment", y_label="Interleukin-6 (pg/ml)",file_stub = "Interleukin-6",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-8, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL8",group_var = "Treatment", y_label="Interleukin-8 (pg/ml)",file_stub = "Interleukin-8",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-10, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL10",group_var = "Treatment", y_label="Interleukin-10 (pg/ml)",file_stub = "Interleukin-10",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-12, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL12",group_var = "Treatment", y_label="Interleukin-12 (pg/ml)",file_stub = "Interleukin-12",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## MIP-1 alpha, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("MIP1alpha",group_var = "Treatment", y_label="MIP-1 alpha (pg/ml)",file_stub = "MIP-1 alpha",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## VEGF, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("VEGF",group_var = "Treatment", y_label="VEGF (pg/ml)",file_stub = "VEGF",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## TNF-alpha, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("TNFalpha",group_var = "Treatment", y_label="TNF-alpha (pg/ml)",file_stub = "TNF-alpha",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## VCAM-1, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("VCAM",group_var = "Treatment", y_label="VCAM-1 (pg/ml)",file_stub = "VCAM-1",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## ICAM, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("ICAM",group_var = "Treatment", y_label="ICAM (pg/ml)",file_stub = "ICAM",data = data_long)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Treatment")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)

# Supplementary Table S6: biochemical and inflammatory profiles: evening vs. morning
# Biochemical
## Glucose, mg/dl
results_lmm_bio <- run_lmm_outcome_biochemical("Glucose",group_var = "Diet_type", y_label="Glucose (mg/dl)",file_stub = "Glucose_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Total cholesterol, mg/dL
results_lmm_bio <- run_lmm_outcome_biochemical("Cholesterol",group_var = "Diet_type", y_label="Total cholesterol (mg/dL)",file_stub = "Cholesterol_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## HDL-cholesterol, mg/dL
results_lmm_bio <- run_lmm_outcome_biochemical("HDL",group_var = "Diet_type", y_label="HDL-cholesterol (mg/dL)",file_stub = "HDL-cholesterol_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## LDL-cholesterol, mg/dL
results_lmm_bio <- run_lmm_outcome_biochemical("LDL",group_var = "Diet_type", y_label="LDL-cholesterol (mg/dL)",file_stub = "LDL-cholesterol_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Triglycerides, mg/dL
results_lmm_bio <- run_lmm_outcome_biochemical("TG",group_var = "Diet_type", y_label="Triglycerides (mg/dL)",file_stub = "Triglycerides_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## ALT, U/L
results_lmm_bio <- run_lmm_outcome_biochemical("ALT",group_var = "Diet_type", y_label="ALT (U/L)",file_stub = "ALT_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## AST, U/L
results_lmm_bio <- run_lmm_outcome_biochemical("AST",group_var = "Diet_type", y_label="AST (U/L)",file_stub = "AST_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Gamma-GT, U/L
results_lmm_bio <- run_lmm_outcome_biochemical("GammaGT",group_var = "Diet_type", y_label="Gamma-GT (U/L)",file_stub = "Gamma-GT_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Folate, ng/ml
results_lmm_bio <- run_lmm_outcome_biochemical("Folate",group_var = "Diet_type", y_label="Folate (ng/ml)",file_stub = "Folate_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Vitamin B12, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("VitB12",group_var = "Diet_type", y_label="Vitamin B12 (pg/ml)",file_stub = "Vitamin-B12_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Ferritin, ng/ml
results_lmm_bio <- run_lmm_outcome_biochemical("Ferritin",group_var = "Diet_type", y_label="Ferritin (ng/ml)",file_stub = "Ferritin_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Iron, μg/dl
results_lmm_bio <- run_lmm_outcome_biochemical("Iron",group_var = "Diet_type", y_label="Iron (μg/dl)",file_stub = "Iron_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Sodium, mEq/L
results_lmm_bio <- run_lmm_outcome_biochemical("Sodium",group_var = "Diet_type", y_label="Sodium (mEq/L)",file_stub = "Sodium_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Potassium, mEq/L
results_lmm_bio <- run_lmm_outcome_biochemical("Potassium",group_var = "Diet_type", y_label="Potassium (mEq/L)",file_stub = "Potassium_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Calcium, mEq/L
results_lmm_bio <- run_lmm_outcome_biochemical("Calcium",group_var = "Diet_type", y_label="Calcium (mEq/L)",file_stub = "Calcium_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Magnesium, mEq/L
results_lmm_bio <- run_lmm_outcome_biochemical("Magnesium",group_var = "Diet_type", y_label="Magnesium (mEq/L)",file_stub = "Magnesium_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Uric acid, mg/dl
results_lmm_bio <- run_lmm_outcome_biochemical("Uric_acid",group_var = "Diet_type", y_label="Uric acid (mg/dl)",file_stub = "Uric_acid_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Creatinine, mg/dl
results_lmm_bio <- run_lmm_outcome_biochemical("Creatinin",group_var = "Diet_type", y_label="Creatinine (mg/dl)",file_stub = "Creatinine_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)

# Inflammatory profile
## Interleukin-1ra, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL1ra",group_var = "Diet_type", y_label="Interleukin-1ra (pg/ml)",file_stub = "Interleukin-1ra_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-1beta, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL1beta",group_var = "Diet_type", y_label="Interleukin-1beta (pg/ml)",file_stub = "Interleukin-1beta_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-2, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL2",group_var = "Diet_type", y_label="Interleukin-2 (pg/ml)",file_stub = "Interleukin-2_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-6, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL6",group_var = "Diet_type", y_label="Interleukin-6 (pg/ml)",file_stub = "Interleukin-6_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-8, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL8",group_var = "Diet_type", y_label="Interleukin-8 (pg/ml)",file_stub = "Interleukin-8_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-10, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL10",group_var = "Diet_type", y_label="Interleukin-10 (pg/ml)",file_stub = "Interleukin-10_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## Interleukin-12, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("IL12",group_var = "Diet_type", y_label="Interleukin-12 (pg/ml)",file_stub = "Interleukin-12_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## MIP-1 alpha, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("MIP1alpha",group_var = "Diet_type", y_label="MIP-1 alpha (pg/ml)",file_stub = "MIP-1 alpha_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## VEGF, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("VEGF",group_var = "Diet_type", y_label="VEGF (pg/ml)",file_stub = "VEGF_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## TNF-alpha, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("TNFalpha",group_var = "Diet_type", y_label="TNF-alpha (pg/ml)",file_stub = "TNF-alpha_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## VCAM-1, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("VCAM",group_var = "Diet_type", y_label="VCAM-1 (pg/ml)",file_stub = "VCAM-1_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)
## ICAM, pg/ml
results_lmm_bio <- run_lmm_outcome_biochemical("ICAM",group_var = "Diet_type", y_label="ICAM (pg/ml)",file_stub = "ICAM_chrono",data = data_long2)
chg_within <- contrast(results_lmm_bio$emm_model, method = "revpairwise", by = "Diet_type")
summary(chg_within, infer = TRUE)
eff <- contrast(results_lmm_bio$emm_model, interaction = "revpairwise") 
summary(eff, infer = TRUE)

# MEQ discussion
data <- data %>%
  mutate(
    MEQ_score_categorized = factor(MEQ_score_categorized, levels = c("0","1"), labels = c("Evening","Morning"))
  )

data <- data %>%
  rename(
    Treatment = `Treatment (Control=0; Intervention=1)`,
    Sex = `Sex (Male=1;Female=0)`,
    Diet_type = `Diet_type (Morning chronotype=1; Evening chronotype=2; Control=3)`
  ) %>%
mutate(Treatment = factor(Treatment, levels = c("0","1"), labels = c("Control","Intervention")))

boxplot(formula = MEQ_score ~ MEQ_score_categorized, data = data)
boxplot(formula = MEQ_score ~ Treatment, data = data)

ggplot(data, aes(x = Treatment, fill = MEQ_score_categorized)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c("Evening" = "#E69F00",
               "Morning" = "#56B4E9")
  ) +
  labs(
    x = "Intervention group",
    y = "Percentage",
    fill = "MEQ category"
  ) +
  theme_classic()

# Is the prportion of norning type patients higher in the control group?
tab <- table(data$Treatment, data$MEQ_score_categorized)
prop.test(
  x = c(tab["Control", "Morning"],
        tab["Intervention", "Morning"]),
  n = c(sum(tab["Control", ]),
        sum(tab["Intervention", ])),
  alternative = "greater",
  correct = FALSE
)

# Linear mixed model with triple interaction
data_long <- data_long %>%
  mutate(MEQ_score_categorized = factor(MEQ_score_categorized, levels = c("0","1"), labels = c("Evening","Morning")))

data_long$MEQ_score_categorized <- relevel(
  factor(data_long$MEQ_score_categorized),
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
confint(model_MEQ, parm = "beta_", method = "profile")

