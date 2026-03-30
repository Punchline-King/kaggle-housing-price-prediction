# Kaggle House Prices Prediction (R)

This repository contains an R workflow for the Kaggle competition:
[House Prices - Advanced Regression Techniques](https://www.kaggle.com/competitions/house-prices-advanced-regression-techniques/data).

## Project Overview

The script [`QA_final.R`](./QA_final.R) performs:
- data filtering/cleaning on the training set
- feature engineering (binary indicators, log transforms, house age, etc.)
- multiple modeling approaches, including:
  - OLS regression
  - best subset / forward / backward variable selection
  - decision tree regression
  - random forest and bagging
- prediction generation on Kaggle test data

## Dataset

Download `train.csv` and `test.csv` from Kaggle:
- https://www.kaggle.com/competitions/house-prices-advanced-regression-techniques/data

## Repository Files

- `QA_final.R`: Main analysis and modeling script
- `README.md`: Project documentation

## R Packages Used

The script uses several packages, including:
- `MASS`
- `olsrr`
- `leaps`
- `caret`
- `tree`
- `randomForest`
- `rpart`
- `tibble`

Install missing packages in R as needed, for example:

```r
install.packages(c("MASS", "olsrr", "leaps", "caret", "tree", "randomForest", "rpart", "tibble"))
```

## How To Run

1. Download Kaggle `train.csv` and `test.csv`.
2. Update file paths in `QA_final.R` to match your local environment.
   - The current script includes Windows absolute paths (for example, `C:\\Users\\...`).
3. Run the script in R / RStudio.

## Notes

- The script is currently written as an end-to-end analysis notebook-style file.
- Some commands are OS-specific (for example, `windows()` plotting calls).
- Output CSV write locations are currently hardcoded and should be adjusted before running.
