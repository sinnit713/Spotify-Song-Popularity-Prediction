
# Dataset

This folder contains the datasets used for the Spotify song popularity analysis.

## Files

| File | Description |
|---|---|
| `spotify_train.csv` | Training dataset used for exploratory analysis, model development and cross-validation. |
| `spotify_validation.csv` | Separate validation dataset used to evaluate model performance on unseen artists. |

## Dataset Overview

- Total records across both files: 28,356 tracks.
- Training records: 22,701 before cleaning.
- Validation records: 5,655 before cleaning.
- Target variable: `track_popularity`.
- Hit definition: popularity score of 70 or above.

## Data Preparation

The analysis applies the same initial cleaning procedure to both datasets.

- Tracks with a tempo value of zero are excluded because this indicates a failed audio analysis.
- Missing artist names are handled by assigning individual track identifiers rather than treating unrelated tracks as one artist.
- Categorical variables are converted into factors where appropriate.
- Additional derived variables are created during analysis.

The training and validation datasets are kept separate throughout model development and evaluation.

## Source and Attribution

The original analysis identifies the dataset as Spotify track data collected from genre playlists around the beginning of 2020 and references TidyTuesday (2020).

The precise original dataset source and applicable licence should be verified before public redistribution.

## Data Usage

These files are provided for the reproducibility of the accompanying analytical project, subject to confirmation of the original dataset's redistribution terms.

