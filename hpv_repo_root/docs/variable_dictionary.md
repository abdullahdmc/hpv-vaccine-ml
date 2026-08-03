# Variable Dictionary

This maps the short variable codes used throughout `hpv_vaccine_ml_pipeline.R`
and `shiny_app/app.R` to their full survey wording and Health Belief Model
(HBM) construct, for readers without the original questionnaire.

## Sociodemographic and background variables

| Code | Description |
|---|---|
| `div` / `div2` | Administrative division (raw); `div2` recodes to Dhaka vs. Other than Dhaka |
| `dist` | District |
| `age` | Age (years) |
| `sex` | Sex |
| `marital_status` / `marital2` | Marital status |
| `religion` | Religion |
| `residence` | Residence (e.g., Rural / Semi-urban / Urban) |
| `education_years` | Years of education |
| `occupation` / `occup2` | Occupation |
| `hcw` | Health care worker status |
| `income_cat` | Monthly household income category (BDT) |
| `family_member` | Number of family members |
| `family_type` | Family type |
| `children_0` | Number of children |
| `daugther_0` | Number of daughters |
| `rel_imp` | Importance of religion |
| `routine_health3` | Routine health checkup behavior |

## Awareness variables

| Code | Description |
|---|---|
| `hpv_heard` | Heard about Human Papillomavirus (HPV) |
| `vac_hear` | Heard about the HPV vaccine |
| `cancer_hear` | Heard about cervical cancer |
| `canvac_hear` | Heard about cervical cancer vaccination |

## HBM Construct: Perceived Vulnerability (`vul_cat`)

| Code | Survey item |
|---|---|
| `vul1` | HPV can cause sexually transmitted disease |
| `vul2` | HPV can cause condyloma/genital warts |
| `vul3` | There is a risk for young women to contract HPV |
| `vul4` | HPV infection is a serious health concern |
| `vul5` | I worry that my child might get HPV |

## HBM Construct: Perceived Severity (`sev_cat`)

| Code | Survey item |
|---|---|
| `sev1` | People with HPV might not have symptoms |
| `sev2` | HPV-associated warts could be uncomfortable or itchy |
| `sev3` | HPV-associated wart is a serious condition |
| `sev4` | HPV-associated cervical cancer is a serious condition |
| `sev5` | HPV-associated cervical cancer can occur in middle age |

## HBM Construct: Perceived Benefit (`ben_cat`)

| Code | Survey item |
|---|---|
| `ben1` | I trust vaccinations as they are getting better all the time because of research |
| `ben2` | The HPV vaccine is effective in preventing condyloma/genital wart among my daughter |
| `ben3` | HPV vaccine will be effective in preventing cervical cancer in my daughter |
| `ben4` | Vaccinated girls are less likely to get HPV than unvaccinated girls |
| `ben5` | HPV vaccination increases awareness of sexually transmitted diseases |

## HBM Construct: Perceived Barrier (`bar_cat`)

| Code | Survey item |
|---|---|
| `bar1` | I shall not vaccinate my daughter as it is painful |
| `bar2` | I shall not vaccinate my daughter as the HPV vaccine can cause an adverse effect |
| `bar3` | I shall not vaccinate my daughter as the HPV vaccine needs two injections |
| `bar4` | The HPV vaccine is so new that I want to wait a while before deciding if my daughter should get it |
| `bar5` | I shall vaccinate my daughter even if it is not free despite knowing that the HPV vaccine costs around 2500 BDT |

## HBM Construct: Cues to Action (`cue`)

| Code | Survey item |
|---|---|
| `cu1` | Have a personal history of cancer |
| `cu2` | Friends or family members have a history of cancer |
| `cu3` | Have a personal history of cervical cancer |
| `cu4` | Friends or family members have a history of cervical cancer |

Cue items are Yes/No responses. In the app and model, `cue` is coded
positive if *any* of `cu1`–`cu4` is "Yes."

## Outcome variables

| Code | Description |
|---|---|
| `vac_accept` | Willing to give HPV vaccine to daughter |
| `vac_if_gov` | Willing to give HPV vaccine to daughter if government provides it free of cost |
| `accept` | Final binary outcome used for modeling: vaccine acceptance ("Yes") vs. non-acceptance ("No") |

## Derived HBM category variables

`vul_cat`, `sev_cat`, `ben_cat`, and `bar_cat` are each derived by summing
the five corresponding 5-point Likert items (Strongly Disagree=1 to
Strongly Agree=5) and categorizing at a sum threshold of ≥20 as the
"high"/"positive" category, consistent with how the Shiny app
(`shiny_app/app.R`) computes these same categories from user input at
prediction time.
