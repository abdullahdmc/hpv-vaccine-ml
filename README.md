# Predicting HPV Vaccine Acceptance Among Parents: A Machine Learning Approach Grounded in the Health Belief Model

This repository contains the full analytical pipeline and deployment code
for a study predicting parental non-acceptance of the HPV vaccine, using
the Health Belief Model (HBM) — perceived vulnerability, severity, benefit,
barrier, and cues to action — as the primary predictor framework.

The broader goal of this work is to support public health resource
allocation by identifying respondent profiles and geographic areas
associated with higher likelihood of vaccine hesitancy.

## Citation

If you use this code, please cite:

> [Author names]. [Manuscript title]. [Journal, year]. [DOI/link once available]

## Repository structure

```
hpv-vaccine-ml/
├── README.md                          <- this file
├── LICENSE
├── .gitignore
├── analysis/
│   └── hpv_vaccine_ml_pipeline.R      <- data prep, model training, evaluation, and comparison
├── data/
│   ├── synthetic_sample_data.csv      <- artificial data for testing the pipeline end-to-end
│   └── README.md                      <- notes on the synthetic data and how to use it
├── shiny_app/
│   ├── app.R                          <- interactive prediction tool (Shiny)
│   ├── 1_prepare_model_for_app.R      <- packages the trained model for the app
│   ├── gb_app_metadata.rds            <- optional; see shiny_app/README_DEPLOYMENT.md
│   └── README_DEPLOYMENT.md           <- step-by-step deployment guide
└── docs/
    └── variable_dictionary.md         <- item codes mapped to survey wording and HBM construct
```

## What's in each part

**`analysis/hpv_vaccine_ml_pipeline.R`**
Loads and prepares the survey dataset, runs descriptive and multivariable
logistic regression, then trains and compares nine classification
algorithms (Logistic Regression, Decision Tree, Random Forest, Gradient
Boosting, XGBoost, SVM, Naive Bayes, KNN, and a Neural Network) using
10-fold cross-validation. Includes threshold optimization for the
imbalanced outcome, DeLong tests for AUC comparison, bootstrapped
confidence intervals, and variable importance visualization. Gradient
Boosting was selected as the final model based on its balance of F1 score,
balanced accuracy, and recall-precision trade-off in this screening
context.

**`shiny_app/`**
An interactive web tool that lets a non-technical user answer the same HBM
survey items and receive a real-time prediction of likely vaccine
acceptance or decline, using the trained Gradient Boosting model. Deployed
publicly via shinyapps.io.

**`docs/variable_dictionary.md`**
A reference table mapping each short variable code (e.g., `vul1`, `sev3`,
`cu2`) used throughout the analysis script and app to its full survey
wording and HBM construct, for anyone reading the code without the
original questionnaire in hand.

## Data availability

The raw participant-level dataset is not included in this repository to
protect participant confidentiality. Researchers interested in the data
may contact the corresponding author to discuss data-sharing arrangements
consistent with the study's ethical approval.

A small **synthetic sample dataset** (`data/synthetic_sample_data.csv`) is
included instead, matching the real dataset's column structure and
approximate class balance, so the analysis pipeline can be run end-to-end
by anyone cloning the repo. See `data/README.md` for details and caveats —
results from the synthetic data are not meaningful and should not be
compared to the manuscript's findings.

## Requirements

Analysis was conducted in R. Key packages: `caret`, `gbm`, `xgboost`,
`randomForest`, `e1071`, `naivebayes`, `nnet`, `pROC`, `flextable`,
`gtsummary`, `haven`. The Shiny app additionally requires `shiny` and
`rsconnect` for deployment. See each script's header for the full list.

## License

This project is licensed under the terms of the [LICENSE](LICENSE) file
in this repository.
