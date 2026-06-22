# DetectCRC: Colorectal Cancer Early Detection Using Longitudinal Primary Care EHR Data

## Overview
 
This project develops machine learning models to identify patients with an as yet undiagnosed case of colorectal cancer (CRC) using routinely collected primary-care electronic health record (EHR) data.

The dataset consists of CRC cases and matched controls extracted from QResearch. Controls were matched to cases at a 1:25 ratio by age, sex, and GP practice.

Models implemented include:

* Logistic Regression
* XGBoost
* LightGBM
* Random Forest

The primary objective is to evaluate whether longitudinal blood test trends and symptom history can improve early CRC detection.

---

## Scripts

| Script | Description |
|----------|----------|
| [model_development_and_testing.R](model_development_and_testing.R) | Model training, testing, evaluation, and interpretation. |
| [odds_ratio_plots.R](odds_ratio_plots.R) | Odds ratio calculation and visualisation. |

---

### Data Availability

The data used in this study consist of confidential, de-identified electronic health records obtained through QResearch under a data-sharing agreement. The data are not publicly available and cannot be redistributed.

This repository therefore contains code and documentation only. No patient-level data are provided. Any example tables or data structures shown in this documentation are illustrative and do not contain real patient information.

---

### Lag Structure

The dataset contains repeated measurements going back 24 months before diagnosis (or equivalent index date for controls).
Non-imputed datasets will contain missing values.

| Variable | Time period before index date |
| -------- | ----------------------------- |
| lag0     | 0–5 months                    |
| lag1     | 6–11 months                   |
| lag2     | 12–17 months                  |
| lag3     | 18–23 months                  |

Example:

| patid | case_flag | hb_lag0 | hb_lag1 | hb_lag2 | hb_lag3 |
| ---------- | --------- | ------- | ------- | ------- | ------- |
| 10001      | 1         | 108     | 115     | 121     | 126     |
| 10002      | 0         | 138     | 139     | 140     | 141     |
| 10003      | 0         | 138     | NA      | 105     | NA      |
| 10004      | 1         | NA      | 122     | NA      | NA      |

The same lag structure is applied to blood tests, symptoms, BMI, smoking status, alcohol intake, and other time-varying variables.

---

### Key Predictor Groups

#### Full Blood Count (FBC)

* Haemoglobin (`hb`)
* Platelets (`platelet`)
* White blood cells (`wbc`)
* Mean corpuscular volume (`mcv`)

#### Symptoms

* Rectal bleeding (`rectalbleed`)
* Abdominal pain (`abdopain`)
* Abdominal mass (`abdomass`)
* Change in bowel habit (`bowelchange`)
* Diarrhoea (`diarrhea`)
* Constipation (`constipation`)
* Weight loss (`weightloss`)
* Appetite loss (`appetiteloss`)
* Tiredness (`tiredness`)

#### Additional Clinical Variables

* BMI (`bmi`)
* Smoking status (`smoke_cat`)
* Alcohol intake (`alcoholintake`)
* Crohn's disease (`crohns`)
* Ulcerative colitis (`UC`)
* Family history of CRC (`fh_crc`)
* Family history of any cancer (`fh_anycancer`)
* Age (`age`)
* Sex (`sex1`)
* Ethnicity (`ethriskid`)

#### Optional Biomarkers

* Albumin (`albumin`)
* Bilirubin (`bilirubin`)
* Alanine aminotransferase (ALT) (`alt`)
* Gamma-glutamyl transferase (GGT) (`ggt`)
* Ferritin (`ferritin`)
* Iron (`ironlevel`)
* Erythrocyte sedimentation rate (ESR) (`esr`)
* C-reactive protein (CRP) (`crp`)


---

### Outcome Variable

```text
case_flag
```

| Value | Meaning                |
| ----- | ---------------------- |
| 1     | Colorectal cancer case |
| 0     | Matched control        |

---

### Train/Test Split

The dataset contains a predefined split:

```text
train_flag
```

| Value | Meaning      |
| ----- | ------------ |
| 1     | Training set |
| 0     | Test set     |

This split is maintained across all analyses.


