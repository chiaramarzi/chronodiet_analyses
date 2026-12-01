setwd("/Users/chiaramarzi/Desktop/misc/2025_Dinu/Chronodiet Manuscript/chronodiet_analyses/")

library(ggplot2)

# CHRONO vs. CONTROL Weight EMMs and SE
emm_df <- data.frame("Group" = c("Chrono", "Control"), 
                     "Weight" = c(-3.8, -2.34),
                     "Low" = c(-4.55, -3.08),
                     "Up" = c(-3.04, -1.61))
(emm_df$Low-emm_df$Weight)/(-1.96)
SE <- 0.38

emm_df$Label_Weight <- sprintf("%.2f", emm_df$Weight)
emm_df$Label_Low <- sprintf("%.2f", emm_df$Weight - SE)
emm_df$Label_Up <- sprintf("%.2f", emm_df$Weight + SE)

ggplot(emm_df, aes(x = Group, y = Weight, fill = Group)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(ymin = Weight - SE,
                    ymax = Weight + SE),
                width = 0.2) +
  geom_text(aes(y = Weight, label = Label_Weight),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = Weight - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = Weight + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(y = "Weight (kg)", x = "") +
  scale_fill_manual(values = c(
    "Chrono" = "tomato",
    "Control" = "steelblue"
  )) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    legend.position = "none"
  )
ggsave("Weight_barplot_groups.png", width = 6, height = 4, dpi = 600)

# DiD and SE
emm_df <- data.frame("Group" = "Chrono - control",
                     "Weight" = -1.45,
                     "Low" = -2.5,
                     "Up" = -0.401)
(emm_df$Low-emm_df$Weight)/(-1.96)
SE <- 0.54
emm_df$Label_Weight <- sprintf("%.2f", emm_df$Weight)
emm_df$Label_Low <- sprintf("%.2f", emm_df$Weight - SE)
emm_df$Label_Up <- sprintf("%.2f", emm_df$Weight + SE)

ggplot(emm_df, aes(x = Group, y = Weight)) +
  geom_col(fill = "turquoise3", width = 0.6) +
  geom_errorbar(aes(ymin = Weight - SE,
                    ymax = Weight + SE),
                width = 0.2) +
  geom_text(aes(y = Weight, label = Label_Weight),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = Weight - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = Weight + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = "Weight (kg)",
    x = ""
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )
ggsave("Weight_barplot_DiD.png", width = 6, height = 4, dpi = 600)

# CHRONO vs. CONTROL BMI EMMs and SE
emm_df <- data.frame("Group" = c("Chrono", "Control"), 
                     "BMI" = c(-1.244, -0.945),
                     "Low" = c(-1.52, -1.21),
                     "Up" = c(-0.969, -0.677))
(emm_df$Low-emm_df$BMI)/(-1.96)
SE <- 0.14
emm_df$Label_BMI <- sprintf("%.3f", emm_df$BMI)
emm_df$Label_Low <- sprintf("%.3f", emm_df$BMI - SE)
emm_df$Label_Up <- sprintf("%.3f", emm_df$BMI + SE)

ggplot(emm_df, aes(x = Group, y = BMI, fill = Group)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(ymin = BMI - SE,
                    ymax = BMI + SE),
                width = 0.2) +
  geom_text(aes(y = BMI, label = Label_BMI),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = BMI - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = BMI + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = expression(BMI~(kg/m^2)),
    x = ""
  ) +
  scale_fill_manual(
    values = c(
      "Chrono" = "tomato",
      "Control" = "steelblue"
    )
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    legend.position = "none"
  )

ggsave("BMI_barplot_groups.png", width = 6, height = 4, dpi = 600)

# DiD and SE
emm_df <- data.frame("Group" = "Chrono - control",
                     "BMI" = -0.298,
                     "Low" =-0.682,
                     "Up" = -0.682)
(emm_df$Low-emm_df$BMI)/(-1.96)
SE <- 0.20
emm_df$Label_BMI <- sprintf("%.3f", emm_df$BMI)
emm_df$Label_Low <- sprintf("%.3f", emm_df$BMI - SE)
emm_df$Label_Up <- sprintf("%.3f", emm_df$BMI + SE)

ggplot(emm_df, aes(x = Group, y = BMI)) +
  geom_col(fill = "turquoise3", width = 0.6) +
  geom_errorbar(aes(ymin = BMI - SE,
                    ymax = BMI + SE),
                width = 0.2) +
  geom_text(aes(y = BMI, label = Label_BMI),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = BMI - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = BMI + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = expression(BMI~(kg/m^2)),
    x = ""
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )

ggsave("BMI_barplot_DiD.png", width = 6, height = 4, dpi = 600)

# CHRONO vs. CONTROL Fat Mass EMMS and SE
emm_df <- data.frame("Group" = c("Chrono", "Control"), 
                     "FM" = c(-3.3, -1.58),
                     "Low" = c(-4.4, -2.66),
                     "Up" = c(-2.194, -0.505))
(emm_df$Low-emm_df$FM)/(-1.96)
SE <- 0.56
emm_df$Label_FM <- sprintf("%.2f", emm_df$FM)
emm_df$Label_Low <- sprintf("%.2f", emm_df$FM - SE)
emm_df$Label_Up <- sprintf("%.2f", emm_df$FM + SE)

ggplot(emm_df, aes(x = Group, y = FM, fill = Group)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(ymin = FM - SE,
                    ymax = FM + SE),
                width = 0.2) +
  geom_text(aes(y = FM, label = Label_FM),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = FM - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = FM + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = "Fat mass (kg)",
    x = ""
  ) +
  scale_fill_manual(
    values = c(
      "Chrono" = "tomato",
      "Control" = "steelblue"
    )
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    legend.position = "none"
  )

ggsave("FM_barplot_groups.png", width = 6, height = 4, dpi = 600)

# DiD and SE
emm_df <- data.frame("Group" = "Chrono - control",
                     "FM" = -1.72,
                     "Low" =-3.26,
                     "Up" = -0.172)
(emm_df$Low-emm_df$FM)/(-1.96)
SE <- 0.79
emm_df$Label_FM <- sprintf("%.2f", emm_df$FM)
emm_df$Label_Low <- sprintf("%.2f", emm_df$FM - SE)
emm_df$Label_Up <- sprintf("%.2f", emm_df$FM + SE)

ggplot(emm_df, aes(x = Group, y = FM)) +
  geom_col(fill = "turquoise3", width = 0.6) +
  geom_errorbar(aes(ymin = FM - SE,
                    ymax = FM + SE),
                width = 0.2) +
  geom_text(aes(y = FM, label = Label_FM),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = FM - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = FM + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = "Fat mass (kg)",
    x = ""
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )

ggsave("FM_barplot_DiD.png", width = 6, height = 4, dpi = 600)

# MORNING vs. EVENING Weight EMMS and SE
emm_df <- data.frame("Group" = c("Evening", "Morning"), 
                     "Weight" = c(-4.16, -3.49),
                     "Low" = c(-5.46, -4.69),
                     "Up" = c(-2.85, -2.3))
(emm_df$Low-emm_df$Weight)/(-1.96)
SE <- 0.66
emm_df$Label_Weight <- sprintf("%.2f", emm_df$Weight)
emm_df$Label_Low <- sprintf("%.2f", emm_df$Weight - SE)
emm_df$Label_Up <- sprintf("%.2f", emm_df$Weight + SE)

ggplot(emm_df, aes(x = Group, y = Weight, fill = Group)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(ymin = Weight - SE,
                    ymax = Weight + SE),
                width = 0.2) +
  geom_text(aes(y = Weight, label = Label_Weight),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = Weight - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = Weight + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = "Weight (kg)",
    x = ""
  ) +
  scale_fill_manual(
    values = c(
      "Evening" = "yellow4",
      "Morning" = "violetred2"
    )
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    legend.position = "none"
  )

ggsave("Weight_barplot_groups_chrono.png", width = 6, height = 4, dpi = 600)

# DiD and SE
emm_df <- data.frame("Group" = "Evening - Morning",
                     "Weight" = -0.663,
                     "Low" = -2.43,
                     "Up" = 1.1)
(emm_df$Low-emm_df$Weight)/(-1.96)
SE <- 0.90
emm_df$Label_Weight <- sprintf("%.3f", emm_df$Weight)
emm_df$Label_Low <- sprintf("%.3f", emm_df$Weight - SE)
emm_df$Label_Up <- sprintf("%.3f", emm_df$Weight + SE)

ggplot(emm_df, aes(x = Group, y = Weight)) +
  geom_col(fill = "turquoise3", width = 0.6) +
  geom_errorbar(aes(ymin = Weight - SE,
                    ymax = Weight + SE),
                width = 0.2) +
  geom_text(aes(y = Weight, label = Label_Weight),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = Weight - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = Weight + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = "Weight (kg)",
    x = ""
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )

ggsave("Weight_barplot_DiD_chrono.png", width = 6, height = 4, dpi = 600)

# MORNING vs. EVENING BMI EMMS and SE
emm_df <- data.frame("Group" = c("Evening", "Morning"), 
                     "BMI" = c(-1.41, -1.1),
                     "Low" = c(-1.86, -1.51),
                     "Up" = c(-0.959, -0.685))
(emm_df$Low-emm_df$BMI)/(-1.96)
SE <- 0.23
emm_df$Label_BMI <- sprintf("%.2f", emm_df$BMI)
emm_df$Label_Low <- sprintf("%.2f", emm_df$BMI - SE)
emm_df$Label_Up <- sprintf("%.2f", emm_df$BMI + SE)

ggplot(emm_df, aes(x = Group, y = BMI, fill = Group)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(ymin = BMI - SE,
                    ymax = BMI + SE),
                width = 0.2) +
  geom_text(aes(y = BMI, label = Label_BMI),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = BMI - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = BMI + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = expression(BMI~(kg/m^2)),
    x = ""
  ) +
  scale_fill_manual(
    values = c(
      "Evening" = "yellow4",
      "Morning" = "violetred2"
    )
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    legend.position = "none"
  )

ggsave("BMI_barplot_groups_chrono.png", width = 6, height = 4, dpi = 600)

# DiD and SE
emm_df <- data.frame("Group" = "Evening - Morning",
                     "BMI" = -0.312,
                     "Low" =-0.926,
                     "Up" = 0.302)
(emm_df$Low-emm_df$BMI)/(-1.96)
SE <- 0.31
emm_df$Label_BMI <- sprintf("%.3f", emm_df$BMI)
emm_df$Label_Low <- sprintf("%.3f", emm_df$BMI - SE)
emm_df$Label_Up <- sprintf("%.3f", emm_df$BMI + SE)

ggplot(emm_df, aes(x = Group, y = BMI)) +
  geom_col(fill = "turquoise3", width = 0.6) +
  geom_errorbar(aes(ymin = BMI - SE,
                    ymax = BMI + SE),
                width = 0.2) +
  geom_text(aes(y = BMI, label = Label_BMI),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = BMI - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = BMI + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = expression(BMI~(kg/m^2)),
    x = ""
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )

ggsave("BMI_barplot_DiD_chrono.png", width = 6, height = 4, dpi = 600)

# MORNING vs. EVENING Fat Mass EMMS and SE
emm_df <- data.frame("Group" = c("Evening", "Morning"), 
                     "FM" = c(-3.9, -2.78),
                     "Low" = c(-5.12, -3.89),
                     "Up" = c(-2.69, -1.67))
(emm_df$Low-emm_df$FM)/(-1.96)
SE <- 0.62
emm_df$Label_FM <- sprintf("%.2f", emm_df$FM)
emm_df$Label_Low <- sprintf("%.2f", emm_df$FM - SE)
emm_df$Label_Up <- sprintf("%.2f", emm_df$FM + SE)

ggplot(emm_df, aes(x = Group, y = FM, fill = Group)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(ymin = FM - SE,
                    ymax = FM + SE),
                width = 0.2) +
  geom_text(aes(y = FM, label = Label_FM),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = FM - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = FM + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = "Fat mass (kg)",
    x = ""
  ) +
  scale_fill_manual(
    values = c(
      "Evening" = "yellow4",
      "Morning" = "violetred2"
    )
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black"),
    legend.position = "none"
  )

ggsave("FM_barplot_groups_chrono.png", width = 6, height = 4, dpi = 600)

# DiD and SE
emm_df <- data.frame("Group" = "Chrono - control",
                     "FM" = -1.12,
                     "Low" =-2.77,
                     "Up" = 0.528)
(emm_df$Low-emm_df$FM)/(-1.96)
SE <- 0.84
emm_df$Label_FM <- sprintf("%.2f", emm_df$FM)
emm_df$Label_Low <- sprintf("%.2f", emm_df$FM - SE)
emm_df$Label_Up <- sprintf("%.2f", emm_df$FM + SE)

ggplot(emm_df, aes(x = Group, y = FM)) +
  geom_col(fill = "turquoise3", width = 0.6) +
  geom_errorbar(aes(ymin = FM - SE,
                    ymax = FM + SE),
                width = 0.2) +
  geom_text(aes(y = FM, label = Label_FM),
            hjust = 1.5, size = 3.5) +
  geom_text(aes(y = FM - SE, label = Label_Low),
            hjust = 1.5, vjust = 1.5, size = 3.5) +
  geom_text(aes(y = FM + SE, label = Label_Up),
            hjust = 1.5, vjust = -0.5, size = 3.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    y = "Fat mass (kg)",
    x = ""
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  )

ggsave("FM_barplot_DiD_chrono.png", width = 6, height = 4, dpi = 600)
