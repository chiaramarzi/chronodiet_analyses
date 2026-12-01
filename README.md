# Chronodiet Analyses

This repository contains the R scripts used for sample size calculation, generation of fake data, and statistical analyses for the Chronodiet study.

## Scripts

- [`sample_size.R`](sample_size.R) – Calculates the required sample size based on the expected difference in body weight between baseline (T0) and follow-up (T1), accounting for within-subject correlation.
- [`create_fake_data.R`](create_fake_data.R) – Generates a fake dataset with the same structure as the analysis dataset, allowing the analysis pipeline to be tested without using real participant data.
- [`analysis.R`](analysis.R) – Performs descriptive statistics, longitudinal analyses, linear mixed-effects models, and generates tables and figures.

## Data availability and reproducibility

For privacy and data protection reasons, the real study dataset cannot be publicly shared. However, `analysis.R` was used to perform the statistical analyses reported in the manuscript *Chronotype-adapted versus standard energy-restricted diets for weight loss in adults with overweight or obesity: the CHRONODIET randomized controlled trial*, submitted to *Communications Medicine* and currently undergoing its first round of peer review.

The fake dataset is provided solely to demonstrate and test the analysis workflow.