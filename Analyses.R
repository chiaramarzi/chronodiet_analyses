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
