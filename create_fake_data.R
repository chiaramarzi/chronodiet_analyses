# ============================================================
# 1. SETUP
# ============================================================

library(dplyr)

set.seed(123)

# ============================================================
# 2. LOAD DATA STRUCTURE
# ============================================================

data_template <- readRDS("data_analysis.rds")

n <- nrow(data_template)

# ============================================================
# 3. GENERATE FAKE DATA
# ============================================================

data_fake <- data_template

for (v in names(data_template)) {

  x <- data_template[[v]]

  # Factor variables
  if (is.factor(x)) {

    valid_values <- x[!is.na(x)]

    if (length(valid_values) > 0) {
      data_fake[[v]] <- factor(
        sample(valid_values, n, replace = TRUE),
        levels = levels(x)
      )
    }

  # Numeric variables
  } else if (is.numeric(x)) {

    valid_values <- x[!is.na(x)]

    if (length(valid_values) > 1) {
      data_fake[[v]] <- sample(
        valid_values, n, replace = TRUE
      )
    } else if (length(valid_values) == 1) {
      data_fake[[v]] <- rep(valid_values, n)
    }

  # Character variables
  } else if (is.character(x)) {

    valid_values <- x[!is.na(x)]

    if (length(valid_values) > 0) {
      data_fake[[v]] <- sample(
        valid_values, n, replace = TRUE
      )
    }
  }
}

# ============================================================
# 4. SAVE FAKE DATASET
# ============================================================

saveRDS(data_fake, "data_analysis_fake.rds")