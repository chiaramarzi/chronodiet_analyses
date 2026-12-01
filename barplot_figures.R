# ============================================================
# Chronodiet RCT
# Barplots of estimated weight and body composition changes
# ============================================================

library(ggplot2)

# ------------------------------------------------------------
# 1. Output directory
# ------------------------------------------------------------

output_dir <- "figures"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}


# ------------------------------------------------------------
# 2. Reusable plotting function
# ------------------------------------------------------------

plot_bar <- function(data,
                     outcome,
                     se,
                     file_name,
                     y_label,
                     colors = NULL,
                     digits = 2,
                     width = 0.7) {

  # Create labels
  data$Label_estimate <- sprintf(
    paste0("%.", digits, "f"), data[[outcome]]
  )

  data$Label_low <- sprintf(
    paste0("%.", digits, "f"), data[[outcome]] - se
  )

  data$Label_up <- sprintf(
    paste0("%.", digits, "f"), data[[outcome]] + se
  )

  # Plot
  p <- ggplot(data, aes(x = Group, y = .data[[outcome]])) +
    geom_col(
      aes(fill = Group),
      width = width
    ) +
    geom_errorbar(
      aes(
        ymin = .data[[outcome]] - se,
        ymax = .data[[outcome]] + se
      ),
      width = 0.2
    ) +
    geom_text(
      aes(
        y = .data[[outcome]],
        label = Label_estimate
      ),
      hjust = 1.5,
      size = 3.5
    ) +
    geom_text(
      aes(
        y = .data[[outcome]] - se,
        label = Label_low
      ),
      hjust = 1.5,
      vjust = 1.5,
      size = 3.5
    ) +
    geom_text(
      aes(
        y = .data[[outcome]] + se,
        label = Label_up
      ),
      hjust = 1.5,
      vjust = -0.5,
      size = 3.5
    ) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed"
    ) +
    labs(
      x = "",
      y = y_label
    ) +
    theme_minimal() +
    theme(
      panel.grid = element_blank(),
      axis.line = element_line(color = "black"),
      axis.ticks = element_line(color = "black"),
      legend.position = "none"
    )

  # Apply colors when supplied
  if (!is.null(colors)) {
  p <- p +
    scale_fill_manual(values = colors)
} else {
  p <- p +
    scale_fill_manual(values = rep("turquoise3", length(unique(data$Group))))
}

  # Save figure
  ggsave(
    filename = file.path(output_dir, file_name),
    plot = p,
    width = 6,
    height = 4,
    dpi = 600
  )

  return(p)
}


# ------------------------------------------------------------
# 3. Chrono vs Control
# ------------------------------------------------------------

# Weight
plot_bar(
  data = data.frame(
    Group = c("Chrono", "Control"),
    Weight = c(-3.8, -2.34)
  ),
  outcome = "Weight",
  se = 0.38,
  file_name = "Weight_barplot_groups.png",
  y_label = "Weight (kg)",
  colors = c(
    "Chrono" = "tomato",
    "Control" = "steelblue"
  )
)

# Weight: between-group difference in change
plot_bar(
  data = data.frame(
    Group = "Chrono - control",
    Weight = -1.45
  ),
  outcome = "Weight",
  se = 0.54,
  file_name = "Weight_barplot_DiD.png",
  y_label = "Weight (kg)"
)

# BMI
plot_bar(
  data = data.frame(
    Group = c("Chrono", "Control"),
    BMI = c(-1.244, -0.945)
  ),
  outcome = "BMI",
  se = 0.14,
  file_name = "BMI_barplot_groups.png",
  y_label = expression(BMI~(kg/m^2)),
  colors = c(
    "Chrono" = "tomato",
    "Control" = "steelblue"
  ),
  digits = 3
)

# BMI: between-group difference in change
plot_bar(
  data = data.frame(
    Group = "Chrono - control",
    BMI = -0.298
  ),
  outcome = "BMI",
  se = 0.20,
  file_name = "BMI_barplot_DiD.png",
  y_label = expression(BMI~(kg/m^2)),
  digits = 3
)

# Fat mass
plot_bar(
  data = data.frame(
    Group = c("Chrono", "Control"),
    FM = c(-3.3, -1.58)
  ),
  outcome = "FM",
  se = 0.56,
  file_name = "FM_barplot_groups.png",
  y_label = "Fat mass (kg)",
  colors = c(
    "Chrono" = "tomato",
    "Control" = "steelblue"
  )
)

# Fat mass: between-group difference in change
plot_bar(
  data = data.frame(
    Group = "Chrono - control",
    FM = -1.72
  ),
  outcome = "FM",
  se = 0.79,
  file_name = "FM_barplot_DiD.png",
  y_label = "Fat mass (kg)"
)


# ------------------------------------------------------------
# 4. Evening vs Morning
# ------------------------------------------------------------

# Weight
plot_bar(
  data = data.frame(
    Group = c("Evening", "Morning"),
    Weight = c(-4.16, -3.49)
  ),
  outcome = "Weight",
  se = 0.66,
  file_name = "Weight_barplot_groups_chrono.png",
  y_label = "Weight (kg)",
  colors = c(
    "Evening" = "yellow4",
    "Morning" = "violetred2"
  )
)

# Weight: Evening - Morning difference in change
plot_bar(
  data = data.frame(
    Group = "Evening - Morning",
    Weight = -0.663
  ),
  outcome = "Weight",
  se = 0.90,
  file_name = "Weight_barplot_DiD_chrono.png",
  y_label = "Weight (kg)",
  digits = 3
)

# BMI
plot_bar(
  data = data.frame(
    Group = c("Evening", "Morning"),
    BMI = c(-1.41, -1.1)
  ),
  outcome = "BMI",
  se = 0.23,
  file_name = "BMI_barplot_groups_chrono.png",
  y_label = expression(BMI~(kg/m^2)),
  colors = c(
    "Evening" = "yellow4",
    "Morning" = "violetred2"
  )
)

# BMI: Evening - Morning difference in change
plot_bar(
  data = data.frame(
    Group = "Evening - Morning",
    BMI = -0.312
  ),
  outcome = "BMI",
  se = 0.31,
  file_name = "BMI_barplot_DiD_chrono.png",
  y_label = expression(BMI~(kg/m^2)),
  digits = 3
)

# Fat mass
plot_bar(
  data = data.frame(
    Group = c("Evening", "Morning"),
    FM = c(-3.9, -2.78)
  ),
  outcome = "FM",
  se = 0.62,
  file_name = "FM_barplot_groups_chrono.png",
  y_label = "Fat mass (kg)",
  colors = c(
    "Evening" = "yellow4",
    "Morning" = "violetred2"
  )
)

# Fat mass: Evening - Morning difference in change
plot_bar(
  data = data.frame(
    Group = "Evening - Morning",
    FM = -1.12
  ),
  outcome = "FM",
  se = 0.84,
  file_name = "FM_barplot_DiD_chrono.png",
  y_label = "Fat mass (kg)"
)
