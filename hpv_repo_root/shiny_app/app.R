#################################################################
# HPV Vaccine Acceptance Prediction — Shiny App
# ---------------------------------------------------------------
# Uses the trained Gradient Boosting model (gb_model_10) to estimate
# whether a respondent is likely to decline HPV vaccination for their
# daughter, based on individual survey items rather than pre-computed
# category scores. Built on the Health Belief Model (HBM) constructs:
# perceived vulnerability, severity, benefit, barrier, and cues to action.
#################################################################

library(shiny)
library(caret)
library(gbm)
library(dplyr)

# ---- Load model + metadata (must sit alongside this app.R) ----
app_metadata <- readRDS("gb_app_metadata.rds")
model <- app_metadata$model
lv <- app_metadata$factor_levels

# =========================================================================
# CONFIG
# ---------------------------------------------------------------
# Derives the "high risk" / positive-outcome label for each HBM category
# directly from the factor levels packaged in gb_app_metadata.rds, so this
# block stays correct automatically as long as "Negative" is present as a
# level for vul_cat/sev_cat/ben_cat/bar_cat/cue, and "No" is present for
# the cu1-cu4 cues-to-action items — matching the current dataset's coding.
#
# If you ever recode these categories again (e.g., different reference
# labels), re-run 1_prepare_model_for_app.R first so gb_app_metadata.rds
# reflects the new levels — this block will then pick them up without
# needing to be edited by hand.
# =========================================================================
CAT_HIGH_VUL   <- lv$vul_cat[which(lv$vul_cat != "Negative")][1]
CAT_LOW_VUL    <- lv$vul_cat[which(lv$vul_cat == "Negative")][1]
CAT_HIGH_SEV   <- lv$sev_cat[which(lv$sev_cat != "Negative")][1]
CAT_LOW_SEV    <- lv$sev_cat[which(lv$sev_cat == "Negative")][1]
CAT_HIGH_BEN   <- lv$ben_cat[which(lv$ben_cat != "Negative")][1]
CAT_LOW_BEN    <- lv$ben_cat[which(lv$ben_cat == "Negative")][1]
CAT_HIGH_BAR   <- lv$bar_cat[which(lv$bar_cat != "Negative")][1]
CAT_LOW_BAR    <- lv$bar_cat[which(lv$bar_cat == "Negative")][1]
CUE_POSITIVE   <- lv$cue[which(lv$cue != "Negative")][1]
CUE_NEGATIVE   <- lv$cue[which(lv$cue == "Negative")][1]
ITEM_YES       <- lv$cu_item[which(lv$cu_item != "No")][1]
ITEM_NO        <- lv$cu_item[which(lv$cu_item == "No")][1]

likert_choices <- setNames(1:5, c("Strongly Disagree", "Disagree", "Neutral",
                                   "Agree", "Strongly Agree"))

likert_input <- function(id, label) {
  radioButtons(id, label, choices = likert_choices, selected = 3, inline = TRUE)
}

yesno_input <- function(id, label) {
  radioButtons(id, label, choices = c("Yes", "No"), selected = "No", inline = TRUE)
}

# =========================================================================
# UI
# =========================================================================
ui <- fluidPage(
  titlePanel("HPV Vaccine Acceptance Predictor"),
  h5("Research tool — estimates likelihood of vaccine non-acceptance based on the Health Belief Model."),
  tabsetPanel(
    id = "wizard",

    tabPanel("1. Background",
      br(),
      fluidRow(
        column(6,
          selectInput("div2", "Division", choices = lv$div2),
          sliderInput("age", "Age (years)",
                      min = floor(app_metadata$age_range[1]),
                      max = ceiling(app_metadata$age_range[2]), value = 30),
          selectInput("sex", "Sex", choices = lv$sex),
          selectInput("marital2", "Marital Status", choices = lv$marital2),
          selectInput("residence", "Residence", choices = lv$residence)
        ),
        column(6,
          sliderInput("education_years", "Years of Education",
                      min = 0, max = ceiling(app_metadata$education_range[2]), value = 10),
          selectInput("occup2", "Occupation", choices = lv$occup2),
          selectInput("income_cat", "Monthly household income (BDT)", choices = lv$income_cat),
          selectInput("family_type", "Family Type", choices = lv$family_type),
          selectInput("routine_health3", "Routine Health Checkup", choices = lv$routine_health3)
        )
      )
    ),

    tabPanel("2. Awareness",
      br(),
      selectInput("hpv_heard", "Have you heard of Human Papilloma Virus (HPV)?", choices = lv$hpv_heard),
      selectInput("vac_hear", "Have you heard of the HPV vaccine?", choices = lv$vac_hear),
      selectInput("cancer_hear", "Have you heard of cervical cancer?", choices = lv$cancer_hear),
      selectInput("canvac_hear", "Have you heard of cervical cancer vaccination?", choices = lv$canvac_hear)
    ),

    tabPanel("3. Perceived Vulnerability",
      br(),
      likert_input("vul1", "HPV can cause sexually transmitted disease"),
      likert_input("vul2", "HPV can cause condyloma/genital warts"),
      likert_input("vul3", "There is a risk for young women to contract HPV"),
      likert_input("vul4", "HPV infection is a serious health concern"),
      likert_input("vul5", "I worry that my child might get HPV")
    ),

    tabPanel("4. Perceived Severity",
      br(),
      likert_input("sev1", "People with HPV might not have symptoms"),
      likert_input("sev2", "HPV-associated warts could be uncomfortable or itchy"),
      likert_input("sev3", "HPV-associated wart is a serious condition"),
      likert_input("sev4", "HPV-associated cervical cancer is a serious condition"),
      likert_input("sev5", "HPV-associated cervical cancer can occur in middle age")
    ),

    tabPanel("5. Perceived Benefit",
      br(),
      likert_input("ben1", "I trust vaccinations as they are improving due to research"),
      likert_input("ben2", "The HPV vaccine is effective in preventing genital warts"),
      likert_input("ben3", "HPV vaccine will be effective in preventing cervical cancer"),
      likert_input("ben4", "Vaccinated girls are less likely to get HPV than unvaccinated girls"),
      likert_input("ben5", "HPV vaccination increases awareness of sexually transmitted diseases")
    ),

    tabPanel("6. Perceived Barrier",
      br(),
      likert_input("bar1", "I shall not vaccinate my daughter as it is painful"),
      likert_input("bar2", "I shall not vaccinate my daughter due to possible adverse effects"),
      likert_input("bar3", "I shall not vaccinate my daughter as it needs two injections"),
      likert_input("bar4", "The HPV vaccine is so new that I want to wait before deciding"),
      likert_input("bar5", "I shall vaccinate my daughter even if it costs around 2500 BDT")
    ),

    tabPanel("7. Cues to Action",
      br(),
      yesno_input("cu1", "Do you have a personal history of cancer?"),
      yesno_input("cu2", "Do friends or family members have a history of cancer?"),
      yesno_input("cu3", "Do you have a personal history of cervical cancer?"),
      yesno_input("cu4", "Do friends or family members have a history of cervical cancer?")
    ),

    tabPanel("8. Result",
      br(),
      actionButton("predict_btn", "Predict Vaccine Acceptance", class = "btn-primary btn-lg"),
      br(), br(),
      uiOutput("result_ui")
    )
  )
)

# =========================================================================
# SERVER
# =========================================================================
server <- function(input, output, session) {

  observeEvent(input$predict_btn, {

    # --- Sum Likert items per HBM construct; threshold at >=20 defines
    #     the "high" category, matching the categorization used when the
    #     model was trained (see hpv_vaccine_ml_pipeline.R, Section 2) ---
    vul_score <- sum(as.numeric(input$vul1), as.numeric(input$vul2), as.numeric(input$vul3),
                      as.numeric(input$vul4), as.numeric(input$vul5))
    sev_score <- sum(as.numeric(input$sev1), as.numeric(input$sev2), as.numeric(input$sev3),
                      as.numeric(input$sev4), as.numeric(input$sev5))
    ben_score <- sum(as.numeric(input$ben1), as.numeric(input$ben2), as.numeric(input$ben3),
                      as.numeric(input$ben4), as.numeric(input$ben5))
    bar_score <- sum(as.numeric(input$bar1), as.numeric(input$bar2), as.numeric(input$bar3),
                      as.numeric(input$bar4), as.numeric(input$bar5))

    vul_cat <- factor(ifelse(vul_score >= 20, CAT_HIGH_VUL, CAT_LOW_VUL), levels = lv$vul_cat)
    sev_cat <- factor(ifelse(sev_score >= 20, CAT_HIGH_SEV, CAT_LOW_SEV), levels = lv$sev_cat)
    ben_cat <- factor(ifelse(ben_score >= 20, CAT_HIGH_BEN, CAT_LOW_BEN), levels = lv$ben_cat)
    bar_cat <- factor(ifelse(bar_score >= 20, CAT_HIGH_BAR, CAT_LOW_BAR), levels = lv$bar_cat)

    # --- Cues to action: positive if ANY of cu1-cu4 is "Yes" ---
    any_cue_yes <- any(c(input$cu1, input$cu2, input$cu3, input$cu4) == "Yes")
    cue <- factor(ifelse(any_cue_yes, CUE_POSITIVE, CUE_NEGATIVE), levels = lv$cue)

    # --- Assemble newdata matching the model's training formula exactly ---
    newdata <- data.frame(
      div2             = factor(input$div2, levels = lv$div2),
      age              = as.numeric(input$age),
      sex              = factor(input$sex, levels = lv$sex),
      marital2         = factor(input$marital2, levels = lv$marital2),
      residence        = factor(input$residence, levels = lv$residence),
      education_years  = as.numeric(input$education_years),
      occup2           = factor(input$occup2, levels = lv$occup2),
      income_cat       = factor(input$income_cat, levels = lv$income_cat),
      family_type      = factor(input$family_type, levels = lv$family_type),
      routine_health3  = factor(input$routine_health3, levels = lv$routine_health3),
      hpv_heard        = factor(input$hpv_heard, levels = lv$hpv_heard),
      vac_hear         = factor(input$vac_hear, levels = lv$vac_hear),
      cancer_hear      = factor(input$cancer_hear, levels = lv$cancer_hear),
      canvac_hear      = factor(input$canvac_hear, levels = lv$canvac_hear),
      vul_cat          = vul_cat,
      sev_cat          = sev_cat,
      ben_cat          = ben_cat,
      bar_cat          = bar_cat,
      cue              = cue
    )

    # --- Predict using the same 0.30 probability cutoff selected during
    #     model evaluation for the Gradient Boosting model (see
    #     hpv_vaccine_ml_pipeline.R, Section 5.4) ---
    pred_prob <- predict(model, newdata, type = "prob")
    prob_no <- pred_prob$No
    pred_class <- ifelse(prob_no > 0.3, "Likely to DECLINE vaccination", "Likely to ACCEPT vaccination")
    risk_color <- ifelse(prob_no > 0.3, "#C0392B", "#1E8449")

    output$result_ui <- renderUI({
      tagList(
        h3(pred_class, style = paste0("color:", risk_color, "; font-weight:bold;")),
        h4(sprintf("Estimated probability of non-acceptance: %.1f%%", prob_no * 100)),
        div(style = "background:#eee; border-radius:8px; width:100%; height:28px; margin-top:10px;",
          div(style = sprintf("background:%s; width:%.1f%%; height:28px; border-radius:8px;",
                               risk_color, prob_no * 100))
        ),
        br(),
        tags$small("This is a probabilistic research estimate, not a clinical or definitive determination.")
      )
    })
  })
}

shinyApp(ui, server)
