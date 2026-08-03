#################################################################
# Step 1 — Package the trained model for the Shiny app
# ---------------------------------------------------------------
# Run this ONCE at the end of your main modeling session, right after
# `gb_model_10` and `data_train` exist in your environment (i.e., after
# running Section 5.4 "Gradient Boosting" of hpv_vaccine_ml_pipeline.R).
#
# This script bundles the trained model + the exact factor levels used
# during training into a single .rds file. Shipping the factor levels
# alongside the model (rather than hardcoding them in app.R) is what
# lets app.R build its dropdowns and validate inputs without ever
# risking a mismatch against what the model was actually trained on.
#################################################################

# Set your own working directory before running
# setwd("path/to/your/project")

library(caret)
library(gbm)

# --- Sanity check: print factor levels before packaging ---
# Compare this printout against the CONFIG block in app.R (Step 2 of the
# README). If any level names differ from what app.R expects, update the
# CONFIG block there — do NOT edit them only here, since app.R reads its
# own hardcoded fallbacks independently of this printout.
cat("=== Factor levels in the trained data (verify against app.R CONFIG) ===\n")
cat("div2:            ", levels(data_train$div2), "\n")
cat("sex:              ", levels(data_train$sex), "\n")
cat("marital2:         ", levels(data_train$marital2), "\n")
cat("residence:        ", levels(data_train$residence), "\n")
cat("occup2:           ", levels(data_train$occup2), "\n")
cat("income_cat:       ", levels(data_train$income_cat), "\n")
cat("family_type:      ", levels(data_train$family_type), "\n")
cat("routine_health3:  ", levels(data_train$routine_health3), "\n")
cat("hpv_heard:        ", levels(data_train$hpv_heard), "\n")
cat("vac_hear:         ", levels(data_train$vac_hear), "\n")
cat("cancer_hear:      ", levels(data_train$cancer_hear), "\n")
cat("canvac_hear:      ", levels(data_train$canvac_hear), "\n")
cat("vul_cat:          ", levels(data_train$vul_cat), "\n")
cat("sev_cat:          ", levels(data_train$sev_cat), "\n")
cat("ben_cat:          ", levels(data_train$ben_cat), "\n")
cat("bar_cat:          ", levels(data_train$bar_cat), "\n")
cat("cue:              ", levels(data_train$cue), "\n")
cat("cu1 (example Yes/No item): ", levels(data_train$cu1), "\n")

# --- Package everything the app needs ---
app_metadata <- list(
  model = gb_model_10,
  factor_levels = list(
    div2             = levels(data_train$div2),
    sex              = levels(data_train$sex),
    marital2         = levels(data_train$marital2),
    residence        = levels(data_train$residence),
    occup2           = levels(data_train$occup2),
    income_cat       = levels(data_train$income_cat),
    family_type      = levels(data_train$family_type),
    routine_health3  = levels(data_train$routine_health3),
    hpv_heard        = levels(data_train$hpv_heard),
    vac_hear         = levels(data_train$vac_hear),
    cancer_hear      = levels(data_train$cancer_hear),
    canvac_hear      = levels(data_train$canvac_hear),
    vul_cat          = levels(data_train$vul_cat),
    sev_cat          = levels(data_train$sev_cat),
    ben_cat          = levels(data_train$ben_cat),
    bar_cat          = levels(data_train$bar_cat),
    cue              = levels(data_train$cue),
    cu_item          = levels(data_train$cu1) # assumes cu1-cu4 share the same Yes/No levels
  ),
  age_range       = range(data_train$age, na.rm = TRUE),
  education_range = range(data_train$education_years, na.rm = TRUE)
)

saveRDS(app_metadata, "gb_app_metadata.rds")
cat("\nSaved gb_app_metadata.rds — copy this file into the Shiny app folder alongside app.R.\n")
