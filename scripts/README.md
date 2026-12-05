
# Analysis Scripts

This folder contains the R code used to conduct the Spotify song popularity analysis.

## Files

| File | Description |
|---|---|
| `spotify_analysis.R` | Main R script covering data preparation, exploratory analysis, statistical modelling, classification and model evaluation. |

## Analysis Workflow

The script is organised into the following stages:

1. Data loading and preparation.
2. Exploratory data analysis.
3. Linear regression and regularisation using Lasso and Ridge.
4. Classification using Logistic Regression, LDA and QDA.
5. Model evaluation, comparison and further analysis.

## Dependencies

The analysis uses the following R packages:

- `dplyr`
- `ggplot2`
- `corrplot`
- `car`
- `sandwich`
- `lmtest`
- `lme4`
- `splines`
- `glmnet`
- `MASS`
- `pROC`
- `knitr`

## Reproducibility

The script uses reproducible random seeds for resampling and cross-validation.

The training and validation datasets are maintained separately to support independent model evaluation.

Execution instructions and file paths will be documented in the main project README once the repository structure is finalised.

