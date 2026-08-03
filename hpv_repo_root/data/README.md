# Synthetic Sample Data

`synthetic_sample_data.csv` contains 200 artificially generated rows that
mirror the column structure, category labels, and approximate class balance
(~14% vaccine non-acceptance) of the real study dataset. **No real
participant data is included anywhere in this repository** — every value
here was randomly generated and is not linked to any actual respondent.

This file exists purely so that `analysis/hpv_vaccine_ml_pipeline.R` can be
run end-to-end by anyone cloning the repo, without access to the original
(confidential) dataset.

## How to use it with the analysis script

To run the script against the synthetic data instead ensure that the pipeline script opens the sample data:

```r
dt <- read.csv("data/synthetic_sample_data.csv", stringsAsFactors = FALSE)
```

Everything downstream (the `as_factor()` calls, labeling, modeling) works
unchanged — `haven::as_factor()` handles plain character columns the same
way it handles labelled Stata columns.

## Caveats

- This is a small (n=200), randomly generated sample meant for testing code
  execution, not for drawing any substantive conclusions. Model performance
  metrics produced from it are not meaningful and should not be compared to
  the manuscript's reported results.
- Associations between predictors and the outcome were only loosely
  simulated (to keep the ~14% class imbalance realistic) and do not reflect
  genuine HBM relationships from the real study.
