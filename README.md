# Spotify-Song-Popularity-Prediction
An exploratory and predictive analytics project investigating the factors associated with Spotify song popularity using statistical learning techniques in R.

# What Makes a Hit? Analysing and Predicting Spotify Song Popularity

An exploratory and predictive analytics project investigating the factors associated with Spotify song popularity using statistical learning techniques in R.

## Project Overview

Why do some Spotify tracks become more popular than others? Can audio characteristics, music genres and release year help identify tracks with hit potential?

This project investigates the factors associated with Spotify track popularity and evaluates how effectively statistical learning models can predict popular tracks.

The analysis uses R to explore track characteristics, examine statistical relationships and compare regression and classification models.

## Objectives

- Explore differences in popularity across music genres and release periods.
- Investigate relationships between audio characteristics and track popularity.
- Identify factors associated with higher hit probability.
- Compare traditional regression with regularised regression techniques.
- Evaluate classification models for identifying potential hits.
- Assess model performance on tracks by previously unseen artists.

## Dataset

The analysis uses 28,356 Spotify tracks, divided into separate training and validation datasets.

The target variable is track popularity, measured on a scale of 0–100. For classification, a hit is defined as a track with a popularity score of 70 or above.

The analysis includes audio characteristics such as:

- Danceability and energy
- Valence and loudness
- Acousticness and instrumentalness
- Speechiness and liveness
- Tempo and duration
- Musical genre and subgenre
- Release year

The original dataset was published as part of the TidyTuesday project on 21 January 2020. The processed training and validation datasets are not included in this public repository. Refer to `data/README.md` for the original source, dataset description and attribution information.

## Methodology

### 1. Exploratory Data Analysis

- Data quality assessment and cleaning
- Popularity comparisons across genres and release periods
- Audio-feature analysis
- Correlation analysis
- Artist-level bootstrap confidence intervals

### 2. Regression Modelling

- Multiple linear regression
- Lasso regression
- Ridge regression
- Artist-grouped cross-validation
- Independent validation performance comparison

### 3. Classification Modelling

- Logistic regression
- Linear Discriminant Analysis (LDA)
- Quadratic Discriminant Analysis (QDA)
- ROC-AUC and precision–recall evaluation
- Classification threshold selection
- Class-weighted logistic regression

### 4. Further Analysis

- Genre and subgenre contributions
- Feature-group comparisons
- Audio-feature interactions
- Model interpretation and practical implications

## Key Findings

- Genre and subgenre provide substantially more information about popularity than individual audio characteristics.
- Instrumentalness shows a notable relationship with hit probability.
- Artist-level differences matter: approximately 28% of popularity variance is attributed to differences between artists in the random-intercept model.
- On the full dataset, OLS, Lasso and Ridge achieve very similar validation performance.
- On smaller training samples, regularised models outperform OLS across the 20 repeated experiments.
- The logistic classification model achieves a validation ROC-AUC of approximately 0.805.
- Classification performance depends on the decision threshold, particularly because hit tracks represent a relatively small proportion of the dataset.

## Validation Approach

To reduce information leakage, tracks by the same artist are kept together during cross-validation. Model performance is evaluated using a separate validation dataset containing tracks by unseen artists.

The analysis also distinguishes between ranking performance, probability estimates and classification decisions rather than relying on accuracy alone.

## Tools and Technologies

- **Language:** R
- **Data manipulation:** dplyr
- **Visualisation:** ggplot2, corrplot
- **Statistical modelling:** stats, MASS, lme4
- **Regularisation:** glmnet
- **Model evaluation:** pROC
- **Inference:** sandwich, lmtest, car

## Repository Structure

```text
spotify-song-popularity-prediction/
├── README.md
├── data/
│   └── README.md
├── scripts/
│   ├── README.md
│   └── spotify_analysis_github.R
├── analysis/
│   ├── README.md
│   └── spotify_song_popularity.Rmd
└── results/
    ├── README.md
    └── figures/
        ├── README.md
        ├── 01_popularity_by_genre.png
        ├── 02_hit_share_audio_features.png
        ├── 05_predictor_group_contribution.png
        └── 06_classification_performance.png
```

## Reproducibility

The repository includes the analytical R script, R Markdown report, project documentation and selected analytical figures.

The original training and validation datasets are not redistributed in this repository. Refer to `data/README.md` for dataset provenance and attribution.

To reproduce the analysis locally:

1. Obtain the required training and validation datasets from their original source, subject to applicable usage terms.
2. Place them in the project's `data/` directory using the filenames `spotify_train.csv` and `spotify_validation.csv`.
3. Open the project root directory in RStudio.
4. Install the required R packages listed in the analysis script.
5. Run `scripts/spotify_analysis_github.R` or knit `analysis/spotify_song_popularity.Rmd`.

The R Markdown report uses the project root as its working directory, allowing the relative data paths to resolve correctly.

## Scope and Limitations

Spotify popularity is a platform-specific measure rather than a direct measure of music quality or long-term commercial success. The analysis identifies statistical associations and predictive patterns; it does not establish causal relationships.

The models are also limited by the available dataset, its playlist-based sampling and the features included in the analysis.

---

*An applied statistical learning project exploring the relationship between music characteristics and Spotify track popularity.*
