# School Remedial Learning Analysis

A reproducible R pipeline for analysing adaptive remedial learning using hierarchical generalized linear mixed models (GLMM).

---

## Overview

This project was developed to analyse learning improvement between **Diagnostic Tests** and **Adaptive Remedial Learning**.

The pipeline automatically:

- imports all Excel files
- validates data consistency
- merges diagnostic and remedial datasets
- transforms data into analysis-ready long format
- validates longitudinal datasets
- fits hierarchical logistic regression models
- generates reproducible reports

---

## Project Structure

```
school-remedial-analysis/
│
├── R/
│   ├── analysis.R
│   ├── config.R
│   ├── functions_import.R
│   ├── functions_validation.R
│   ├── functions_merge.R
│   ├── functions_long.R
│   ├── functions_validate_long.R
│   ├── functions_hierarchial.R
│   ├── functions_export.R
│   └── ...
│
├── data/
│   ├── raw/
│   ├── interim/
│   └── processed/
│
├── reports/
│   └── report_hierarchical.Rmd
│
├── results/
│   ├── models/
│   ├── figures/
│   ├── tables/
│   └── workspace.RData
│
├── README.md
└── school-remedial-analysis.Rproj
```

---

## Workflow

```
Raw Excel Files
        │
        ▼
Import
        │
        ▼
Validation
        │
        ▼
Merge Diagnostic + Remedial
        │
        ▼
Long Dataset
        │
        ▼
Long Validation
        │
        ▼
Hierarchical GLMM
        │
        ▼
Model Comparison
        │
        ▼
PDF Report
```

---

## Data Pipeline

### 1. Import

Reads every school, class and topic automatically.

Output:

- Diagnostic dataset
- Remedial dataset

---

### 2. Validation

Checks

- duplicated students
- duplicated NIS
- missing values
- score consistency
- inventory completeness

---

### 3. Merge

Diagnostic and remedial data are merged using

```
NIS
```

as the primary key.

---

### 4. Long Dataset

The merged dataset is converted into an analysis-ready long format.

Each observation represents

```
Student × Item × Attempt
```

Variables include

- answer
- correct
- package
- attempt
- duration
- emotion
- topic

---

### 5. Long Validation

Checks

- duplicate observations
- missing students
- missing attempts
- invalid values
- longitudinal completeness

---

### 6. Hierarchical Analysis

Models are fitted sequentially.

Model 0

```
correct ~ 1
```

Null model.

---

Model 1

```
correct ~ attempt
```

Learning effect.

---

Model 2

```
correct ~ attempt + item + topic
```

Learning model.

---

Model 3

```
correct ~ attempt + item + topic +
(attempt | student)
```

Random growth model.

---

Model 4

```
correct ~ item +
package +
duration +
...
```

Remedial process model.

---

## Statistical Framework

The response variable is

```
Correct (0/1)
```

Therefore

```
Generalized Linear Mixed Model
(GLMM)
```

with

```
Logit Link
```

is employed.

Random effects include

- Student
- Class
- School (when multiple schools are available)

                    ANALYSIS
                       │
          ┌────────────┴────────────┐
          │                         │

  ITEM-LEVEL GLMM STUDENT-LEVEL
  │ │
  correct skor_diag
  │ skor_rem
  │ gain
  ▼ ▼
  predicted probability paired score plot
  OR forest plot gain distribution
  marginal effects

---

## Running the Analysis

Open the project

```
school-remedial-analysis.Rproj
```

Run

```r
source("R/analysis.R")
```

The pipeline will

1. Import data
2. Validate data
3. Merge datasets
4. Create long dataset
5. Validate long dataset
6. Fit hierarchical models
7. Save fitted models
8. Generate analysis report

---

## Outputs

Generated automatically

```
results/models/
```

contains

- model_null.rds
- model_attempt.rds
- model_learning.rds
- model_growth.rds
- model_full.rds

```
results/workspace.RData
```

contains every fitted object.

```
reports/
```

contains the reproducible R Markdown report.

---

## Required Packages

Main packages

- dplyr
- tidyr
- readr
- readxl
- writexl
- stringr
- purrr
- lme4
- broom.mixed
- knitr
- rmarkdown
- ggplot2

---

## Future Development

Planned extensions

- Remedial 2
- Remedial 3
- Multiple schools
- Item Response Theory (IRT)
- Bayesian GLMM
- Learning trajectory visualization
- Automated dashboard
- Shiny interface

---

## License

This repository is intended for academic research.

Please cite the project appropriately if reused in publications.
