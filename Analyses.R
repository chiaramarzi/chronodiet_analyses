setwd("/Users/chiaramarzi/Desktop/misc/2025_Dinu/Chronodiet Manuscript/chronodiet_analyses/")

library(dplyr)
library(readxl)
library(tableone)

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
