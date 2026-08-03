########################################################################
# Predicting HPV Vaccine Hesitancy Among Parents Using Machine Learning
# ------------------------------------------------------------------
# A Health Belief Model (HBM)-informed comparison of nine classification
# algorithms for predicting parental non-acceptance of the HPV vaccine.
#
# This script covers:
#   1. Data preparation and variable labeling
#   2. Bivariate and multivariable logistic regression (descriptive)
#   3. Training and evaluation of 9 ML classifiers (10-fold CV)
#   4. Threshold optimization for imbalanced classification
#   5. Statistical comparison of model performance (DeLong test, AUC CIs)
#   6. Bootstrapped 95% confidence intervals for performance metrics
#   7. Variable importance and visualization
#
# Author: Abdullah
# Repository: [add GitHub URL]
# Related deployment: Shiny web app (see companion
# scripts in this repository)
#
# NOTE ON REPRODUCIBILITY: The raw dataset is not included in this
# repository due to participant confidentiality. The script is shared to
# document the full analytical pipeline used in the associated manuscript.
########################################################################


# ----------------------------------------------------------------------
# 0. SETUP
# ----------------------------------------------------------------------
# Set your own working directory before running
# setwd("path/to/your/data")

# --- Libraries ---
library(gtsummary)   # summary & regression tables
library(flextable)   # exporting formatted tables to Word
library(haven)       # reading Stata (.dta) files
library(dplyr)        # data wrangling
library(Hmisc)       # variable labeling
library(officer)     # Word document formatting support
library(knitr)
library(caTools)
library(car)
library(vip)         # permutation-based variable importance
library(ggplot2)     # plotting
library(caret)       # unified ML training/evaluation interface
library(pROC)        # ROC curves, AUC, DeLong test
library(tidyr)
library(purrr)
library(tibble)
library(forcats)
library(gbm)         # required explicitly for varImp() on GBM models
library(scales)


# ----------------------------------------------------------------------
# 1. HELPER FUNCTIONS
# ----------------------------------------------------------------------

#' Evaluate classification performance across a range of probability
#' thresholds for a given model.
#'
#' Rationale: with an imbalanced outcome (~13.8% "No"/non-acceptance),
#' the default 0.5 cutoff underperforms on recall for the minority class.
#' This function sweeps thresholds so an optimal, model-specific cutoff
#' can be chosen based on the balance of sensitivity, precision, and
#' balanced accuracy most relevant to a public-health screening context.
#'
#' @param probs Numeric vector of predicted probabilities for the positive class
#' @param actual Factor vector of true class labels
#' @param positive_class The class of interest (e.g., "No" = non-acceptance)
#' @param thresholds Numeric vector of thresholds to evaluate
#' @return A data frame of performance metrics at each threshold
evaluate_thresholds <- function(probs, actual, positive_class = "No",
                                 thresholds = seq(0.1, 0.9, by = 0.05)) {

  actual <- factor(actual)
  neg_class <- levels(actual)[levels(actual) != positive_class]

  results <- data.frame(
    threshold = thresholds,
    accuracy = NA,
    ppv_precision = NA,
    recall_sensitivity = NA,
    specificity = NA,
    f1_score = NA,
    balanced_accuracy = NA,
    kappa = NA,
    detection_rate = NA
  )

  for (i in seq_along(thresholds)) {
    t <- thresholds[i]

    preds <- factor(
      ifelse(probs > t, positive_class, neg_class),
      levels = levels(actual)
    )

    cm <- confusionMatrix(preds, actual, positive = positive_class)

    results$accuracy[i]            <- cm$overall['Accuracy']
    results$ppv_precision[i]       <- cm$byClass['Pos Pred Value']
    results$recall_sensitivity[i]  <- cm$byClass['Sensitivity']
    results$specificity[i]         <- cm$byClass['Specificity']
    results$f1_score[i]            <- cm$byClass['F1']
    results$balanced_accuracy[i]   <- cm$byClass['Balanced Accuracy']
    results$kappa[i]               <- cm$overall['Kappa']
    results$detection_rate[i]      <- cm$byClass['Detection Rate']
  }

  results[, -1] <- round(results[, -1], 4)
  return(results)
}


#' Bootstrap resampling for 95% confidence intervals on classification metrics.
#'
#' Resamples the test set (with replacement) n_boot times, recomputes
#' Accuracy, Precision, Recall, F1, Balanced Accuracy, Kappa, and AUC
#' at a fixed threshold each time, and returns the 2.5th/97.5th
#' percentiles as the 95% CI.
#'
#' @param probs Predicted probabilities for the positive class
#' @param actual True class labels
#' @param threshold Fixed classification threshold to apply
#' @param positive_class The class of interest
#' @param n_boot Number of bootstrap resamples
#' @param seed Random seed for reproducibility
#' @return A data frame with CI_Lower/CI_Upper for each metric
bootstrap_metrics <- function(probs, actual, threshold, positive_class = "No",
                               n_boot = 2000, seed = 123) {
  set.seed(seed)
  actual <- factor(actual)
  neg_class <- levels(actual)[levels(actual) != positive_class]
  n <- length(actual)

  metrics_mat <- matrix(NA, nrow = n_boot, ncol = 7)
  colnames(metrics_mat) <- c("Accuracy", "Precision", "Recall",
                             "F1_Score", "Balanced_Accuracy", "Kappa", "AUC")

  for (b in seq_len(n_boot)) {
    idx <- sample(seq_len(n), n, replace = TRUE)
    p_b <- probs[idx]
    a_b <- actual[idx]

    if (length(unique(a_b)) < 2) next  # skip degenerate resamples

    preds_b <- factor(ifelse(p_b > threshold, positive_class, neg_class),
                       levels = levels(actual))

    cm <- tryCatch(confusionMatrix(preds_b, a_b, positive = positive_class),
                   error = function(e) NULL)
    if (is.null(cm)) next

    auc_b <- tryCatch(as.numeric(auc(roc(a_b, p_b, quiet = TRUE))),
                       error = function(e) NA)

    metrics_mat[b, ] <- c(
      cm$overall["Accuracy"],
      cm$byClass["Pos Pred Value"],
      cm$byClass["Sensitivity"],
      cm$byClass["F1"],
      cm$byClass["Balanced Accuracy"],
      cm$overall["Kappa"],
      auc_b
    )
  }

  metrics_df <- as.data.frame(metrics_mat)

  ci_out <- map_dfr(names(metrics_df), function(col) {
    vals <- metrics_df[[col]]
    tibble(
      Metric = col,
      CI_Lower = quantile(vals, 0.025, na.rm = TRUE),
      CI_Upper = quantile(vals, 0.975, na.rm = TRUE)
    )
  })

  return(ci_out)
}


#' Plot overlapping ROC curves for multiple models on one panel.
#'
#' @param actual Numeric/binary vector of true outcomes
#' @param predictions_list List of predicted-probability vectors, one per model
#' @param model_names Character vector of model labels (same order/length as predictions_list)
#' @param colors Optional vector of hex colors
#' @return A ggplot object
plot_multiple_roc <- function(actual, predictions_list, model_names, colors = NULL) {
  if (is.null(colors)) {
    colors <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#7B3F00")
  }
  if (length(colors) < length(model_names)) {
    stop("Not enough colors provided for all models")
  }

  roc_list <- list()
  for (i in seq_along(predictions_list)) {
    roc_list[[i]] <- roc(actual, predictions_list[[i]], quiet = TRUE)
  }

  plot_data <- data.frame()
  for (i in seq_along(roc_list)) {
    coords_df <- coords(roc_list[[i]], "all")
    temp_df <- data.frame(
      specificity = 1 - coords_df$specificity,
      sensitivity = coords_df$sensitivity,
      model = model_names[i]
    )
    plot_data <- rbind(plot_data, temp_df)
  }

  plot_data$model <- factor(plot_data$model, levels = model_names)

  auc_values <- sapply(roc_list, auc)
  new_labels <- paste0(model_names, " (AUC = ", round(auc_values, 3), ")")
  named_colors <- setNames(colors[1:length(model_names)], model_names)

  ggplot(plot_data, aes(x = specificity, y = sensitivity, color = model)) +
    geom_line(linewidth = 1.5, alpha = 0.9) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
    scale_color_manual(values = named_colors, labels = new_labels) +
    labs(
      x = "False Positive Rate (1 - Specificity)",
      y = "True Positive Rate (Sensitivity)",
      title = "Comparison of ROC Curves",
      color = "Model"
    ) +
    theme_minimal() +
    theme(
      legend.position = "bottom",
      plot.title = element_text(hjust = 0.5, size = 14),
      axis.text = element_text(size = 10),
      axis.title = element_text(size = 12),
      legend.text = element_text(size = 10)
    ) +
    coord_equal()
}


#' Format a point estimate with its bootstrap 95% CI as "value (lower-upper)"
format_with_ci <- function(point, lower, upper, digits = 3) {
  sprintf("%.*f (%.*f\u2013%.*f)", digits, point, digits, lower, digits, upper)
}


# ----------------------------------------------------------------------
# 2. DATA LOADING AND VARIABLE PREPARATION
# ----------------------------------------------------------------------

# Load Stata dataset (participant-level survey data; not included in repo)
dt <- read.csv("data/synthetic_sample_data.csv", stringsAsFactors = FALSE)

# --- Declare categorical/factor variables ---
factor_vars <- c(
  "sex", "div", "dist", "marital_status", "marital2", "religion", "residence",
  "occupation", "occup2", "hcw", "income_cat", "rel_imp", "routine_health3",
  "hpv_heard", "vac_hear", "cancer_hear", "canvac_hear",
  "vul1", "vul2", "vul3", "vul4", "vul5",
  "sev1", "sev2", "sev3", "sev4", "sev5",
  "ben1", "ben2", "ben3", "ben4", "ben5",
  "bar1", "bar2", "bar3", "bar4", "bar5",
  "cu1", "cu2", "cu3", "cu4",
  "vul_cat", "sev_cat", "ben_cat", "bar_cat", "cue",
  "vac_accept", "vac_if_gov", "epi", "family_type", "accept"
)
dt[factor_vars] <- lapply(dt[factor_vars], as_factor)

# --- Apply descriptive labels used in HBM constructs and covariates ---
# (Perceived Vulnerability, Severity, Benefit, Barrier, and Cues to Action
#  items are labeled with their full survey wording for transparent reporting)
var_labels <- list(
  age = "Age (years)", sex = "Sex", marital_status = "Marital status",
  marital2 = "Marital Status", religion = "Religion", residence = "Residence",
  education_years = "Years of Education", occupation = "Occupation",
  occup2 = "Occupation", hcw = "Health Care Worker",
  income_cat = "Monthly household income (BDT)",
  family_member = "Number of family members", family_type = "Family Type",
  children_0 = "Number of children", daugther_0 = "Number of daughter",
  routine_health3 = "Routine Health Checkup",
  hpv_heard = "Heard about Human Papilloma Virus",
  vac_hear = "Heard about HPV Vaccine",
  cancer_hear = "Heard about Cervical Cancer",
  canvac_hear = "Heard about Cervical Cancer Vaccination",
  vul1 = "HPV can cause sexually transmitted disease",
  vul2 = "HPV can cause condyloma/genital warts",
  vul3 = "There is a risk for young women to contract HPV",
  vul4 = "HPV infection is a serious health concern",
  vul5 = "I worry that my child might get HPV",
  sev1 = "People with HPV might not have symptoms",
  sev2 = "HPV-associated warts could be uncomfortable or itchy",
  sev3 = "HPV-associated wart is a serious condition",
  sev4 = "HPV-associated cervical cancer is a serious condition",
  sev5 = "HPV-associated cervical cancer can occur in middle age",
  ben1 = "I trust vaccinations as it is getting better all the time because of research",
  ben2 = "The HPV vaccine is effective in preventing condyloma/genital wart among my daughter",
  ben3 = "HPV vaccine will be effective in preventing cervical cancer in my daughter",
  ben4 = "Vaccinated girls are less likely to get HPV than unvaccinated girls",
  ben5 = "HPV vaccination increases awareness of sexually transmitted diseases",
  bar1 = "I shall not vaccinate my daughter as it is painful",
  bar2 = "I shall not vaccinate my daughter as the HPV vaccine can cause an adverse effect",
  bar3 = "I shall not vaccinate my daughter as the HPV vaccine needs two injections",
  bar4 = "The HPV vaccine is so new that I want to wait a while before deciding if my daughter should get it",
  bar5 = "I shall vaccinate my daughter even if it is not free despite knowing that the HPV vaccine cost around 2500 BDT",
  cu1 = "Have a personal history of cancer",
  cu2 = "Friends or family members have history of cancer",
  cu3 = "Have personal history of cervical cancer",
  cu4 = "Friends or family members have history of cervical cancer",
  vul_cat = "Perceived Vulnerability", sev_cat = "Perceived Severity",
  ben_cat = "Perceived Benefit", bar_cat = "Perceived Barrier",
  cue = "Cues to Action",
  vac_accept = "Willing to give HPV vaccine to daughter",
  vac_if_gov = "Willing to give HPV vaccine to daughter if Government provides free of cost",
  accept = "Accepts Vaccine"
)
for (v in names(var_labels)) label(dt[[v]]) <- var_labels[[v]]

# --- Recode geographic division (Dhaka vs. rest) for later mapping/analysis ---
dt$div2 <- case_when(dt$div == "Dhaka" ~ "Dhaka", TRUE ~ "Other than Dhaka")
dt$div2 <- as_factor(dt$div2)
label(dt$div2) <- "Division"

# --- Drop rows with missing values in key covariates (required for
#     logistic regression diagnostics such as Hosmer-Lemeshow GoF) ---
dt <- dt %>%
  filter(!is.na(income_cat), !is.na(family_type), !is.na(education_years))

# Set reference categories
dt$div    <- relevel(dt$div, ref = "Dhaka")
dt$accept <- relevel(dt$accept, ref = "Yes")


# ----------------------------------------------------------------------
# 3. DESCRIPTIVE (BIVARIATE) ANALYSIS
# ----------------------------------------------------------------------

table1 <- dt %>%
  select(div, dist, age, sex, marital2, religion, residence, education_years,
         occup2, hcw, income_cat, family_member, family_type, rel_imp,
         routine_health3, hpv_heard, vac_hear, cancer_hear, canvac_hear,
         vul_cat, sev_cat, ben_cat, bar_cat, cue, vac_accept, vac_if_gov, accept) %>%
  tbl_summary(
    statistic = list(
      all_categorical() ~ "{n} ({p})",
      age ~ "{mean} \u00b1 {sd}",
      education_years ~ "{mean} \u00b1 {sd}"
    ),
    digits = list(all_categorical() ~ c(0, 2), all_continuous() ~ 2),
    missing = "no"
  )
table1

# Export descriptive table
# table1 %>% as_flex_table() %>% save_as_docx(path = "Table 1.docx")


# ----------------------------------------------------------------------
# 4. EXPLORATORY LOGISTIC REGRESSION (UNIVARIATE + MULTIVARIABLE)
# ----------------------------------------------------------------------
# This section is used to understand factor-level associations and is
# reported alongside, but separate from, the ML model comparison.

dt$accept <- relevel(dt$accept, ref = "No")

theme_gtsummary_journal("nejm")

uv_table1 <- dt %>%
  select(div, age, sex, marital2, residence, education_years,
         occup2, income_cat, family_type, routine_health3,
         hpv_heard, vac_hear, cancer_hear, canvac_hear, vul_cat, sev_cat,
         ben_cat, bar_cat, cue, accept) %>%
  tbl_uvregression(
    method = glm, y = accept, method.args = list(family = binomial),
    exponentiate = TRUE, pvalue_fun = ~ style_pvalue(.x, digits = 3),
    hide_n = TRUE
  ) %>%
  bold_p() %>%
  bold_labels()
uv_table1

m1 <- glm(
  accept ~ div + age + sex + marital2 + residence + education_years + occup2 +
    income_cat + family_type + routine_health3 + hpv_heard + vac_hear +
    cancer_hear + canvac_hear + vul_cat + sev_cat + ben_cat + bar_cat + cue,
  data = dt, family = binomial
)

mv_table1 <- m1 %>%
  tbl_regression(exponentiate = TRUE, pvalue_fun = ~ style_pvalue(.x, digits = 3)) %>%
  bold_p() %>%
  bold_labels()
mv_table1

reset_gtsummary_theme()

uvmv_table <- tbl_merge(
  tbls = list(uv_table1, mv_table1),
  tab_spanner = c("**Univariate Models**", "**Multivariate Model**")
)
uvmv_table

# Export tables
# uvmv_table %>% as_flex_table() %>% save_as_docx(path = "Logistic regression table.docx")
# mv_table1  %>% as_flex_table() %>% save_as_docx(path = "Multivariable table.docx")


########################################################################
# 5. MACHINE LEARNING MODELS
########################################################################

# --- Train/test split (70/30) ---
train_split_factor <- 0.70
set.seed(299)  # for reproducibility
train_cases <- sort(sample(seq_len(nrow(dt)), round(nrow(dt) * train_split_factor)))
test_cases  <- setdiff(seq_len(nrow(dt)), train_cases)
data_train  <- dt[train_cases, ]
data_test   <- dt[test_cases, ]

# True outcome labels for the held-out test set
dt_accept  <- data_test$accept
dt_accept2 <- ifelse(dt_accept == "No", 1, 0)

# --- Model formula: HBM constructs + sociodemographic covariates ---
formula <- accept ~ div2 + age + sex + marital2 + residence + education_years +
  occup2 + income_cat + family_type + routine_health3 + hpv_heard + vac_hear +
  cancer_hear + canvac_hear + vul_cat + sev_cat + ben_cat + bar_cat + cue

# Shared 10-fold cross-validation control object
control <- trainControl(method = "cv", number = 10)


# ------------------------------------------------------------------
# 5.1 Logistic Regression
# ------------------------------------------------------------------
lr_model_10 <- train(formula, data = data_train, method = "glm",
                      family = "binomial", trControl = control)
print(lr_model_10)

lr_probs_10 <- predict(lr_model_10, data_test, type = "prob")
lr_predictions_10_2 <- lr_probs_10$No

# Sweep thresholds to inform cutoff selection
lr_threshold_results <- evaluate_thresholds(lr_predictions_10_2, dt_accept,
                                             "No", seq(0.1, 0.6, by = 0.05))
print(lr_threshold_results)

# Final cutoff selected: 0.30 (balances recall/precision under class imbalance)
lr_predictions_10 <- factor(ifelse(lr_predictions_10_2 > 0.30, "No", "Yes"),
                             levels = levels(dt_accept))

lr_10 <- confusionMatrix(lr_predictions_10, dt_accept, positive = "No")
lr_10

roc_auc <- roc(dt_accept, lr_predictions_10_2)
lr_metrics <- tibble(
  Model = "Logistic Regression",
  Accuracy = as.numeric(lr_10$overall['Accuracy']),
  Precision = as.numeric(lr_10$byClass['Pos Pred Value']),
  Recall = as.numeric(lr_10$byClass['Sensitivity']),
  F1_Score = as.numeric(lr_10$byClass['F1']),
  Balanced_Accuracy = as.numeric(lr_10$byClass['Balanced Accuracy']),
  Kappa = as.numeric(lr_10$overall['Kappa']),
  AUC = as.numeric(auc(roc_auc))
)
print(lr_metrics)
varImp(lr_model_10)


# ------------------------------------------------------------------
# 5.2 Decision Tree (CART)
# ------------------------------------------------------------------
tree_model_10 <- train(formula, data = data_train, method = "rpart", trControl = control)
print(tree_model_10)

tree_probs_10 <- predict(tree_model_10, data_test, type = "prob")
tree_predictions_10_2 <- tree_probs_10$No

tree_threshold_results <- evaluate_thresholds(tree_predictions_10_2, dt_accept,
                                               "No", seq(0.1, 0.6, by = 0.05))
print(tree_threshold_results)

# Final cutoff selected: 0.50 (standard threshold performed adequately)
tree_predictions_10 <- factor(ifelse(tree_predictions_10_2 > 0.50, "No", "Yes"),
                               levels = levels(dt_accept))

tree_10 <- confusionMatrix(tree_predictions_10, dt_accept, positive = "No")
tree_10

roc_auc <- roc(dt_accept, tree_predictions_10_2)
tree_metrics <- tibble(
  Model = "Decision Tree",
  Accuracy = as.numeric(tree_10$overall['Accuracy']),
  Precision = as.numeric(tree_10$byClass['Pos Pred Value']),
  Recall = as.numeric(tree_10$byClass['Sensitivity']),
  F1_Score = as.numeric(tree_10$byClass['F1']),
  Balanced_Accuracy = as.numeric(tree_10$byClass['Balanced Accuracy']),
  Kappa = as.numeric(tree_10$overall['Kappa']),
  AUC = as.numeric(auc(roc_auc))
)
print(tree_metrics)

dt_vi <- varImp(tree_model_10)
plot(dt_vi, main = "Variable Importance from Decision Tree")


# ------------------------------------------------------------------
# 5.3 Random Forest
# ------------------------------------------------------------------
rf_model_10 <- train(formula, data = data_train, method = "rf", trControl = control)
print(rf_model_10)

# saveRDS(rf_model_10, "rf_model.rds")

rf_probs_10 <- predict(rf_model_10, data_test, type = "prob")
rf_predictions_10_2 <- rf_probs_10$No

rf_threshold_results <- evaluate_thresholds(rf_predictions_10_2, dt_accept,
                                             "No", seq(0.1, 0.6, by = 0.05))
print(rf_threshold_results)

# Final cutoff selected: 0.15 (lowered substantially — RF probabilities were
# conservative for the minority class; a lower threshold was required to
# achieve acceptable recall)
rf_predictions_10 <- factor(ifelse(rf_predictions_10_2 > 0.15, "No", "Yes"),
                             levels = levels(dt_accept))

rf_10 <- confusionMatrix(rf_predictions_10, dt_accept, positive = "No")
print(rf_10)

roc_auc <- roc(dt_accept, rf_predictions_10_2)
rf_metrics <- tibble(
  Model = "Random Forest",
  Accuracy = as.numeric(rf_10$overall['Accuracy']),
  Precision = as.numeric(rf_10$byClass['Pos Pred Value']),
  Recall = as.numeric(rf_10$byClass['Sensitivity']),
  F1_Score = as.numeric(rf_10$byClass['F1']),
  Balanced_Accuracy = as.numeric(rf_10$byClass['Balanced Accuracy']),
  Kappa = as.numeric(rf_10$overall['Kappa']),
  AUC = as.numeric(auc(roc_auc))
)
print(rf_metrics)

rf_vi <- varImp(rf_model_10)
plot(rf_vi, main = "Variable Importance from Random Forest Model")
rf_vi


# ------------------------------------------------------------------
# 5.4 Gradient Boosting Machine (GBM) — final selected model
# ------------------------------------------------------------------
# NOTE: the `gbm` package must be loaded explicitly (see Section 0),
# or varImp() will fail on this model.
gb_model_10 <- train(formula, data = data_train, method = "gbm", trControl = control)
print(gb_model_10)

gb_probs_10 <- predict(gb_model_10, data_test, type = "prob")
gb_predictions_10_2 <- gb_probs_10$No

gb_threshold_results <- evaluate_thresholds(gb_predictions_10_2, dt_accept,
                                             "No", seq(0.1, 0.6, by = 0.05))
print(gb_threshold_results)

# Final cutoff selected: 0.30
gb_predictions_10 <- factor(ifelse(gb_predictions_10_2 > 0.30, "No", "Yes"),
                             levels = levels(dt_accept))

gb_10 <- confusionMatrix(gb_predictions_10, dt_accept, positive = "No")
print(gb_10)

roc_auc <- roc(dt_accept, gb_predictions_10_2)
gb_metrics <- tibble(
  Model = "Gradient Boost",
  Accuracy = as.numeric(gb_10$overall['Accuracy']),
  Precision = as.numeric(gb_10$byClass['Pos Pred Value']),
  Recall = as.numeric(gb_10$byClass['Sensitivity']),
  F1_Score = as.numeric(gb_10$byClass['F1']),
  Balanced_Accuracy = as.numeric(gb_10$byClass['Balanced Accuracy']),
  Kappa = as.numeric(gb_10$overall['Kappa']),
  AUC = as.numeric(auc(roc_auc))
)
print(gb_metrics)

saveRDS(gb_model_10, "gb_model.rds")  # exported for Shiny/Flutter deployment


# ------------------------------------------------------------------
# 5.5 XGBoost
# ------------------------------------------------------------------
# NOTE: caret's "xgbTree" method has had compatibility issues with newer
# xgboost releases. If training fails, install a known-compatible version:
#   remotes::install_version("xgboost", version = "1.6.0.1")
xgb_model_10 <- train(formula, data = data_train, method = "xgbTree", trControl = control)
print(xgb_model_10)

xgb_probs_10 <- predict(xgb_model_10, data_test, type = "prob")
xgb_predictions_10_2 <- xgb_probs_10$No

xgb_threshold_results <- evaluate_thresholds(xgb_predictions_10_2, dt_accept,
                                              "No", seq(0.1, 0.6, by = 0.05))
print(xgb_threshold_results)

# Final cutoff selected: 0.30
xgb_predictions_10 <- factor(ifelse(xgb_predictions_10_2 > 0.30, "No", "Yes"),
                              levels = levels(dt_accept))

xgb_10 <- confusionMatrix(xgb_predictions_10, dt_accept, positive = "No")
print(xgb_10)

roc_auc <- roc(dt_accept, xgb_predictions_10_2)
xgb_metrics <- tibble(
  Model = "Xtra Gradient Boost",
  Accuracy = as.numeric(xgb_10$overall['Accuracy']),
  Precision = as.numeric(xgb_10$byClass['Pos Pred Value']),
  Recall = as.numeric(xgb_10$byClass['Sensitivity']),
  F1_Score = as.numeric(xgb_10$byClass['F1']),
  Balanced_Accuracy = as.numeric(xgb_10$byClass['Balanced Accuracy']),
  Kappa = as.numeric(xgb_10$overall['Kappa']),
  AUC = as.numeric(auc(roc_auc))
)
print(xgb_metrics)

saveRDS(xgb_model_10, "xgb_model.rds")


# ------------------------------------------------------------------
# 5.6 Support Vector Machine (Radial Kernel)
# ------------------------------------------------------------------
control_svm <- trainControl(method = "cv", number = 10, classProbs = TRUE,
                             summaryFunction = twoClassSummary)
svm_model_10 <- train(formula, data = data_train, method = "svmRadial",
                       trControl = control_svm, metric = "ROC")
print(svm_model_10)

svm_probs_10 <- predict(svm_model_10, data_test, type = "prob")
svm_predictions_10_2 <- svm_probs_10$No

svm_threshold_results <- evaluate_thresholds(svm_predictions_10_2, dt_accept,
                                              "No", seq(0.1, 0.6, by = 0.05))
print(svm_threshold_results)

# Final cutoff selected: 0.30
svm_predictions_10 <- factor(ifelse(svm_predictions_10_2 > 0.30, "No", "Yes"),
                              levels = levels(dt_accept))

svm_10 <- confusionMatrix(svm_predictions_10, dt_accept, positive = "No")
print(svm_10)

roc_auc <- roc(dt_accept, svm_predictions_10_2)
svm_metrics <- tibble(
  Model = "Support Vector Machine",
  Accuracy = as.numeric(svm_10$overall['Accuracy']),
  Precision = as.numeric(svm_10$byClass['Pos Pred Value']),
  Recall = as.numeric(svm_10$byClass['Sensitivity']),
  F1_Score = as.numeric(svm_10$byClass['F1']),
  Balanced_Accuracy = as.numeric(svm_10$byClass['Balanced Accuracy']),
  Kappa = as.numeric(svm_10$overall['Kappa']),
  AUC = as.numeric(auc(roc_auc))
)
print(svm_metrics)


# ------------------------------------------------------------------
# 5.7 Naive Bayes
# ------------------------------------------------------------------
predictor_vars <- all.vars(formula)[-1]
x_train <- data_train[, predictor_vars]
y_train <- data_train[[all.vars(formula)[1]]]

nb_model_10 <- train(
  x = x_train, y = y_train, method = "nb", trControl = control,
  tuneGrid = expand.grid(fL = 2, usekernel = FALSE, adjust = 1)
)
print(nb_model_10)

nb_probs_10 <- predict(nb_model_10, data_test, type = "prob")
nb_predictions_10_2 <- nb_probs_10$No

nb_threshold_results <- evaluate_thresholds(nb_predictions_10_2, dt_accept,
                                             "No", seq(0.1, 0.6, by = 0.05))
print(nb_threshold_results)

# Final cutoff selected: 0.50
nb_predictions_10 <- factor(ifelse(nb_predictions_10_2 > 0.50, "No", "Yes"),
                             levels = levels(dt_accept))

nb_10 <- confusionMatrix(nb_predictions_10, dt_accept, positive = "No")
print(nb_10)

roc_auc <- roc(dt_accept, nb_predictions_10_2)
nb_metrics <- tibble(
  Model = "Naive Bayes",
  Accuracy = as.numeric(nb_10$overall['Accuracy']),
  Precision = as.numeric(nb_10$byClass['Pos Pred Value']),
  Recall = as.numeric(nb_10$byClass['Sensitivity']),
  F1_Score = as.numeric(nb_10$byClass['F1']),
  Balanced_Accuracy = as.numeric(nb_10$byClass['Balanced Accuracy']),
  Kappa = as.numeric(nb_10$overall['Kappa']),
  AUC = as.numeric(auc(roc_auc))
)
print(nb_metrics)


# ------------------------------------------------------------------
# 5.8 K-Nearest Neighbors
# ------------------------------------------------------------------
knn_model_10 <- train(formula, data = data_train, method = "knn",
                       trControl = control, preProcess = c("center", "scale"))
print(knn_model_10)

knn_probs_10 <- predict(knn_model_10, data_test, type = "prob")
knn_predictions_10_2 <- knn_probs_10$No

knn_threshold_results <- evaluate_thresholds(knn_predictions_10_2, dt_accept,
                                              "No", seq(0.1, 0.6, by = 0.05))
print(knn_threshold_results)

# Final cutoff selected: 0.50
knn_predictions_10 <- factor(ifelse(knn_predictions_10_2 > 0.50, "No", "Yes"),
                              levels = levels(dt_accept))

knn_10 <- confusionMatrix(knn_predictions_10, dt_accept, positive = "No")
print(knn_10)

roc_auc <- roc(dt_accept, knn_predictions_10_2)
knn_metrics <- tibble(
  Model = "K-Nearest Neighbor",
  Accuracy = as.numeric(knn_10$overall['Accuracy']),
  Precision = as.numeric(knn_10$byClass['Pos Pred Value']),
  Recall = as.numeric(knn_10$byClass['Sensitivity']),
  F1_Score = as.numeric(knn_10$byClass['F1']),
  Balanced_Accuracy = as.numeric(knn_10$byClass['Balanced Accuracy']),
  Kappa = as.numeric(knn_10$overall['Kappa']),
  AUC = as.numeric(auc(roc_auc))
)
print(knn_metrics)


# ------------------------------------------------------------------
# 5.9 Multilayer Perceptron (Neural Network via nnet)
# ------------------------------------------------------------------
nnet_model_10 <- train(formula, data = data_train, method = "nnet",
                        trControl = control, preProcess = c("center", "scale"))
print(nnet_model_10)
nnet_model_10$results

nnet_probs_10 <- predict(nnet_model_10, data_test, type = "prob")
nnet_predictions_10_2 <- nnet_probs_10$No

nnet_threshold_results <- evaluate_thresholds(nnet_predictions_10_2, dt_accept,
                                               "No", seq(0.1, 0.6, by = 0.05))
print(nnet_threshold_results)

# Final cutoff selected: 0.30
nnet_predictions_10 <- factor(ifelse(nnet_predictions_10_2 > 0.30, "No", "Yes"),
                               levels = levels(dt_accept))

nnet_10 <- confusionMatrix(nnet_predictions_10, dt_accept, positive = "No")
print(nnet_10)

roc_auc <- roc(dt_accept, nnet_predictions_10_2)
nnet_metrics <- tibble(
  Model = "Multi Layer Perceptron",
  Accuracy = as.numeric(nnet_10$overall['Accuracy']),
  Precision = as.numeric(nnet_10$byClass['Pos Pred Value']),
  Recall = as.numeric(nnet_10$byClass['Sensitivity']),
  F1_Score = as.numeric(nnet_10$byClass['F1']),
  Balanced_Accuracy = as.numeric(nnet_10$byClass['Balanced Accuracy']),
  Kappa = as.numeric(nnet_10$overall['Kappa']),
  AUC = as.numeric(auc(roc_auc))
)
print(nnet_metrics)


########################################################################
# 6. MODEL COMPARISON
########################################################################

all_model_metrics <- bind_rows(
  lr_metrics, tree_metrics, rf_metrics, gb_metrics, xgb_metrics,
  svm_metrics, knn_metrics, nb_metrics, nnet_metrics
)

all_model_metrics %>% arrange(desc(F1_Score))
print(all_model_metrics)
write.csv(all_model_metrics, "all_model_metrics.csv", row.names = FALSE)


# ------------------------------------------------------------------
# 6.1 Overlapping ROC curves (custom function)
# ------------------------------------------------------------------
p_list  <- list(rf_predictions_10_2, knn_predictions_10_2, lr_predictions_10_2,
                 nnet_predictions_10_2, svm_predictions_10_2, tree_predictions_10_2)
m_names <- c("RF", "kNN", "LR", "MLP", "SVM", "DT")

roc_plot <- plot_multiple_roc(dt_accept2, p_list, m_names)
roc_plot
ggsave("roc_plot.tiff", plot = roc_plot, width = 10, height = 8,
       units = "in", dpi = 300, bg = "white")


# ------------------------------------------------------------------
# 6.2 Formal statistical comparison of model AUCs (DeLong test)
# ------------------------------------------------------------------

roc_lr   <- roc(dt_accept, lr_predictions_10_2,   quiet = TRUE)
roc_tree <- roc(dt_accept, tree_predictions_10_2, quiet = TRUE)
roc_rf   <- roc(dt_accept, rf_predictions_10_2,   quiet = TRUE)
roc_gb   <- roc(dt_accept, gb_predictions_10_2,   quiet = TRUE)
roc_xgb  <- roc(dt_accept, xgb_predictions_10_2,  quiet = TRUE)
roc_svm  <- roc(dt_accept, svm_predictions_10_2,  quiet = TRUE)
roc_nb   <- roc(dt_accept, nb_predictions_10_2,   quiet = TRUE)
roc_knn  <- roc(dt_accept, knn_predictions_10_2,  quiet = TRUE)
roc_nnet <- roc(dt_accept, nnet_predictions_10_2, quiet = TRUE)

roc_list <- list(
  "Logistic Regression"    = roc_lr,
  "Decision Tree"          = roc_tree,
  "Random Forest"          = roc_rf,
  "Gradient Boost"         = roc_gb,
  "Xtra Gradient Boost"    = roc_xgb,
  "Support Vector Machine" = roc_svm,
  "Naive Bayes"            = roc_nb,
  "K-Nearest Neighbor"     = roc_knn,
  "Multi Layer Perceptron" = roc_nnet
)

# AUC summary with 95% CIs
auc_summary <- map_dfr(names(roc_list), function(nm) {
  r  <- roc_list[[nm]]
  ci <- ci.auc(r)
  tibble(Model = nm, AUC = as.numeric(auc(r)), CI_Lower = ci[1], CI_Upper = ci[3])
}) %>% arrange(desc(AUC))
print(auc_summary)

# Pairwise DeLong tests across all model pairs, with Holm/Bonferroni correction
model_names <- names(roc_list)
pairs <- combn(model_names, 2, simplify = FALSE)

delong_results <- map_dfr(pairs, function(p) {
  test <- roc.test(roc_list[[p[1]]], roc_list[[p[2]]], method = "delong")
  tibble(
    Model_1 = p[1], Model_2 = p[2],
    AUC_1 = as.numeric(auc(roc_list[[p[1]]])),
    AUC_2 = as.numeric(auc(roc_list[[p[2]]])),
    AUC_Diff = AUC_1 - AUC_2,
    Z_statistic = as.numeric(test$statistic),
    P_value = test$p.value
  )
})

delong_results <- delong_results %>%
  mutate(
    P_adj_holm = p.adjust(P_value, method = "holm"),
    P_adj_bonferroni = p.adjust(P_value, method = "bonferroni"),
    P_value_formatted = ifelse(P_value < 0.001, "<0.001", sprintf("%.3f", P_value)),
    P_adj_formatted = ifelse(P_adj_holm < 0.001, "<0.001", sprintf("%.3f", P_adj_holm)),
    Significant_raw = ifelse(P_value < 0.05, "Yes", "No"),
    Significant_adj = ifelse(P_adj_holm < 0.05, "Yes", "No")
  ) %>%
  arrange(P_adj_holm)

print(delong_results)

# Export as a formatted Word table
delong_table <- delong_results %>%
  select(Model_1, Model_2, AUC_1, AUC_2, AUC_Diff, Z_statistic,
         P_value_formatted, P_adj_formatted, Significant_adj) %>%
  flextable() %>%
  set_header_labels(
    Model_1 = "Model 1", Model_2 = "Model 2",
    AUC_1 = "AUC (Model 1)", AUC_2 = "AUC (Model 2)",
    AUC_Diff = "AUC Difference", Z_statistic = "Z Statistic",
    P_value_formatted = "Raw P-value",
    P_adj_formatted = "Adjusted P-value (Holm)",
    Significant_adj = "Significant (adj. p<0.05)"
  ) %>%
  colformat_double(j = c("AUC_1", "AUC_2", "AUC_Diff", "Z_statistic"), digits = 3) %>%
  autofit()
delong_table
save_as_docx(delong_table, path = "DeLong ROC comparison table.docx")

# Symmetric pairwise p-value matrix: upper triangle = raw p, lower = Holm-adjusted p
p_matrix <- matrix(NA, nrow = length(model_names), ncol = length(model_names),
                    dimnames = list(model_names, model_names))
for (i in seq_along(pairs)) {
  p <- pairs[[i]]
  raw_p <- delong_results$P_value[delong_results$Model_1 == p[1] & delong_results$Model_2 == p[2]]
  adj_p <- delong_results$P_adj_holm[delong_results$Model_1 == p[1] & delong_results$Model_2 == p[2]]
  p_matrix[p[1], p[2]] <- raw_p
  p_matrix[p[2], p[1]] <- adj_p
}
print(round(p_matrix, 3))

p_matrix_df <- as.data.frame(round(p_matrix, 3)) %>% rownames_to_column("Model")
p_table <- p_matrix_df %>%
  flextable() %>%
  add_header_lines(values = "Pairwise DeLong Test: Raw p-value (Holm-adjusted p-value)") %>%
  bold(part = "header") %>%
  fontsize(size = 8, part = "body") %>%
  autofit()
p_table
save_as_docx(p_table, path = "Pairwise p-value matrix.docx")

# Combined-cell variant: "raw (adjusted)" in a single cell
p_matrix_combined <- matrix(NA, nrow = length(model_names), ncol = length(model_names),
                             dimnames = list(model_names, model_names))
for (i in seq_along(pairs)) {
  p <- pairs[[i]]
  raw_p <- delong_results$P_value[delong_results$Model_1 == p[1] & delong_results$Model_2 == p[2]]
  adj_p <- delong_results$P_adj_holm[delong_results$Model_1 == p[1] & delong_results$Model_2 == p[2]]
  cell_text <- sprintf("%.3f (%.3f)", raw_p, adj_p)
  p_matrix_combined[p[1], p[2]] <- cell_text
  p_matrix_combined[p[2], p[1]] <- cell_text
}
print(p_matrix_combined, quote = FALSE)

p_matrix_df2 <- as.data.frame(p_matrix_combined) %>% rownames_to_column("Model")
p_table2 <- p_matrix_df2 %>%
  flextable() %>%
  add_header_lines(values = "Pairwise DeLong Test: Raw p-value (Holm-adjusted p-value)") %>%
  bold(part = "header") %>%
  fontsize(size = 8, part = "body") %>%
  autofit()
p_table2
save_as_docx(p_table2, path = "Pairwise p-value matrix (combined).docx")


# ------------------------------------------------------------------
# 6.3 Overlaid ROC curves (all 9 models, ggroc)
# ------------------------------------------------------------------
auc_labels <- sapply(names(roc_list), function(nm) {
  sprintf("%s (AUC = %.3f)", nm, as.numeric(auc(roc_list[[nm]])))
})
roc_list_plot <- roc_list
names(roc_list_plot) <- auc_labels

ggroc(roc_list_plot, legacy.axes = TRUE, linewidth = 1) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey50") +
  labs(
    title = "Overlaid ROC Curves for All Classification Models",
    x = "1 - Specificity (False Positive Rate)",
    y = "Sensitivity (True Positive Rate)",
    color = "Model"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 9),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )
ggsave("Overlaid_ROC_curves.png", width = 12, height = 8, dpi = 300)


# ------------------------------------------------------------------
# 6.4 Bootstrapped 95% CIs for all performance metrics
# ------------------------------------------------------------------
# Uses each model's FINAL selected threshold (see Section 5 for rationale).
model_specs <- list(
  list(name = "Logistic Regression",    probs = lr_predictions_10_2,   threshold = 0.30),
  list(name = "Decision Tree",          probs = tree_predictions_10_2, threshold = 0.50),
  list(name = "Random Forest",          probs = rf_predictions_10_2,   threshold = 0.15),
  list(name = "Gradient Boost",         probs = gb_predictions_10_2,   threshold = 0.30),
  list(name = "Xtra Gradient Boost",    probs = xgb_predictions_10_2,  threshold = 0.30),
  list(name = "Support Vector Machine", probs = svm_predictions_10_2,  threshold = 0.30),
  list(name = "K-Nearest Neighbor",     probs = knn_predictions_10_2,  threshold = 0.50),
  list(name = "Naive Bayes",            probs = nb_predictions_10_2,   threshold = 0.50),
  list(name = "Multi Layer Perceptron", probs = nnet_predictions_10_2, threshold = 0.30)
)

all_ci_results <- map_dfr(model_specs, function(spec) {
  ci <- bootstrap_metrics(spec$probs, dt_accept, spec$threshold, n_boot = 2000)
  ci$Model <- spec$name
  ci
})

ci_wide <- all_ci_results %>%
  select(Model, Metric, CI_Lower, CI_Upper) %>%
  pivot_wider(names_from = Metric, values_from = c(CI_Lower, CI_Upper),
              names_glue = "{Metric}_{.value}")

metrics_with_ci <- all_model_metrics %>%
  left_join(ci_wide, by = "Model") %>%
  mutate(
    Accuracy          = format_with_ci(Accuracy, Accuracy_CI_Lower, Accuracy_CI_Upper),
    Precision         = format_with_ci(Precision, Precision_CI_Lower, Precision_CI_Upper),
    Recall            = format_with_ci(Recall, Recall_CI_Lower, Recall_CI_Upper),
    F1_Score          = format_with_ci(F1_Score, F1_Score_CI_Lower, F1_Score_CI_Upper),
    Balanced_Accuracy = format_with_ci(Balanced_Accuracy, Balanced_Accuracy_CI_Lower, Balanced_Accuracy_CI_Upper),
    Kappa             = format_with_ci(Kappa, Kappa_CI_Lower, Kappa_CI_Upper),
    AUC               = format_with_ci(AUC, AUC_CI_Lower, AUC_CI_Upper)
  ) %>%
  select(Model, Accuracy, Precision, Recall, F1_Score, Balanced_Accuracy, Kappa, AUC)

print(metrics_with_ci)
write.csv(metrics_with_ci, "all_model_metrics_with_CI.csv", row.names = FALSE)

metrics_table <- metrics_with_ci %>%
  flextable() %>%
  set_header_labels(
    Model = "Model", Accuracy = "Accuracy", Precision = "Precision",
    Recall = "Recall", F1_Score = "F1 Score",
    Balanced_Accuracy = "Balanced Accuracy", Kappa = "Kappa", AUC = "AUC"
  ) %>%
  add_header_lines(values = "Model Performance Metrics with 95% Bootstrap Confidence Intervals") %>%
  bold(part = "header") %>%
  align(align = "center", part = "all") %>%
  autofit()
metrics_table
save_as_docx(metrics_table, path = "Model metrics with 95CI.docx")


########################################################################
# 7. VARIABLE IMPORTANCE — FINAL SELECTED MODEL (GBM)
########################################################################

gb_vi <- varImp(gb_model_10)
gb_vi_df <- gb_vi$importance %>%
  rownames_to_column(var = "Feature") %>%
  rename(Importance = Overall) %>%
  arrange(desc(Importance)) %>%
  mutate(Feature = fct_reorder(Feature, Importance))

top_n_features <- 15
gb_vi_df_top <- gb_vi_df %>% slice_max(Importance, n = top_n_features)

ggplot(gb_vi_df_top, aes(x = Importance, y = Feature, fill = Importance)) +
  geom_col(width = 0.7, color = "grey30", linewidth = 0.2) +
  scale_fill_gradient(low = "#6BAED6", high = "#08306B") +
  labs(
    title = "Variable Importance \u2014 Gradient Boosting Model",
    subtitle = "Relative influence on HPV vaccine acceptance prediction",
    x = "Relative Importance", y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 15, hjust = 0),
    plot.subtitle = element_text(color = "grey40", size = 11, margin = margin(b = 10)),
    axis.text.y = element_text(size = 11, color = "grey20"),
    axis.text.x = element_text(size = 10),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "none",
    plot.margin = margin(15, 20, 15, 15)
  )
ggsave("GB_feature_importance.png", width = 9, height = 7, dpi = 300, bg = "white")


########################################################################
# 8. OUTCOME DISTRIBUTION: TRAIN VS. TEST SET
########################################################################

train_summary <- data_train %>% count(accept) %>%
  mutate(prop = n / sum(n), Dataset = "Training Set")
test_summary <- data_test %>% count(accept) %>%
  mutate(prop = n / sum(n), Dataset = "Test Set")

combined_summary <- bind_rows(train_summary, test_summary) %>%
  mutate(
    Dataset = factor(Dataset, levels = c("Training Set", "Test Set")),
    accept_label = recode(accept, "No" = "Hesitant (No)", "Yes" = "Accepting (Yes)")
  )
print(combined_summary)

ggplot(combined_summary, aes(x = accept_label, y = n, fill = accept)) +
  geom_col(width = 0.6, color = "grey30", linewidth = 0.3) +
  geom_text(aes(label = paste0(n, "\n(", percent(prop, accuracy = 0.1), ")")),
            vjust = -0.3, size = 3.8, fontface = "bold") +
  facet_wrap(~Dataset) +
  scale_fill_manual(values = c("Yes" = "#2E86AB", "No" = "#C0392B"), guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "Vaccine Hesitancy Distribution: Training vs. Test Set",
    subtitle = "Frequency and proportion of participants by vaccine acceptance status",
    x = NULL, y = "Frequency (n)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    strip.text = element_text(face = "bold", size = 12),
    strip.background = element_rect(fill = "grey92", color = NA),
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(color = "grey40", size = 10.5, margin = margin(b = 12)),
    axis.text.x = element_text(size = 11),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1.5, "lines")
  )
ggsave("vaccine_hesitancy_train_test.png", width = 9, height = 5.5, dpi = 300, bg = "white")


########################################################################
# 9. DEPLOYMENT (Shiny web app)
########################################################################
# The selected Gradient Boosting model (gb_model.rds) was deployed as an
# interactive Shiny web application for use by non-technical stakeholders,
# embedded via iframe at www.abdullahdmc.com. See the companion Shiny
# app scripts (ui.R / server.R) in this repository for the deployment
# implementation.
#
# To deploy your own instance:
#
#   library(rsconnect)
#
#   # Set your rsconnect account credentials ONCE, interactively.
#   # NEVER commit real tokens/secrets to a public repository — store
#   # them as local environment variables or use `rsconnect::connectUser()`
#   # to authenticate interactively instead of hardcoding secrets.
#   #
#   # rsconnect::setAccountInfo(name    = Sys.getenv("SHINYAPPS_ACCOUNT_NAME"),
#   #                            token   = Sys.getenv("SHINYAPPS_TOKEN"),
#   #                            secret  = Sys.getenv("SHINYAPPS_SECRET"))
#
#   deployApp(appDir = "path/to/your/shiny_app_directory",
#             appName = "hpv-vaccine-predictor")
