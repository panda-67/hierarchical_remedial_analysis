# Hierarchical Remedial Learning Analysis

An R-based research pipeline for analyzing students' performance in the **Bilangan Bulat (Integers)** topic across Diagnostic and adaptive Remedial assessments delivered through GetSmart.

The project integrates recursive Excel data discovery, metadata extraction, data validation, student identity matching, adaptive progression auditing, response-level transformation, paired-score analysis, and binomial generalized linear mixed-effects modeling (GLMM).

---

## 1. Research Overview

### 1.1 Background

This project analyzes students' performance in two assessment stages:

1. **Diagnostic** — an initial assessment consisting of 15 items.
2. **Remedial** — an adaptive assessment consisting of three sequential packages: A, B, and C, with 10 items per package.

The Remedial assessment follows a progression mechanism based on the student's performance in the preceding package. Students who meet the passing threshold can stop, while students who do not meet the threshold proceed to the next package.

Consequently, students do not necessarily answer the same number of items or complete the same packages. This structure must be considered when constructing analysis datasets, calculating scores, and fitting statistical models.

### 1.2 Research Topic

The analysis is restricted to:

**Bilangan Bulat (Integers)**

Files belonging to other topics are retained in the source inventory for traceability but are excluded from the analytical dataset.

### 1.3 Assessment Structure

| Assessment | Structure      | Number of items |
| ---------- | -------------- | --------------: |
| Diagnostic | One assessment |              15 |
| Remedial   | Package A      |              10 |
| Remedial   | Package B      |              10 |
| Remedial   | Package C      |              10 |

The Remedial packages are sequential stages of one adaptive assessment, not three independent assessments administered to every student.

---

## 2. Research Questions

The analytical workflow is organized around three research questions.

### RQ1 — Diagnostic-to-Remedial Score Change

**How do students' scores change from the Diagnostic assessment to the Remedial assessment through GetSmart, both overall and at the individual level?**

The analysis examines:

- Diagnostic and Remedial score distributions.
- Paired Diagnostic–Remedial score differences.
- Overall observed score change.
- Individual student score trajectories.
- Variation in observed changes across students.

The Remedial score for this research question is based on the student's terminal package: the furthest Remedial package in which the student recorded at least one actual response.

The resulting score difference is interpreted as an **observed score change**, not as a causal effect of the GetSmart platform or remedial intervention.

Diagnostic and Remedial assessments have different numbers of items, and their psychometric equivalence has not been established. Therefore, comparisons between their scores require cautious interpretation.

### RQ2 — Predictors of Correct Remedial Responses

**How are Diagnostic score, Diagnostic assessment duration, and Remedial item response duration associated with the probability of a correct response in the Remedial assessment?**

The analysis uses item-level binary responses and a binomial-logit mixed-effects model.

The predictors are:

- Diagnostic score: student-level predictor.
- Diagnostic assessment duration: student-level predictor.
- Remedial item response duration: item-level predictor.

The outcome is whether a Remedial item was answered correctly.

Only actual answered responses that pass the adaptive progression audit are eligible for this analysis. Unanswered items and structurally unavailable responses are not coded as incorrect observations in the item-level model.

### RQ3 — Between-Student and Between-Item Variation

**How much variation in the tendency to answer Remedial items correctly exists between students and between items after accounting for the three predictors?**

This analysis examines the random-effect components of the GLMM, particularly:

- Between-student variation in the tendency to answer correctly.
- Between-item variation in difficulty or response probability.
- Residual variation after accounting for the fixed predictors.
- Intraclass correlation or other appropriate variance-partition measures.

RQ3 uses the same fitted model as RQ2 when the model specification supports both research questions. A separate model is not automatically required.

---

## 3. Adaptive Remedial Assessment Design

### 3.1 Progression Rules

The Remedial assessment follows the sequence below:

1. Every eligible student starts with Package A.
2. A student who passes Package A stops the Remedial assessment.
3. A student who fails Package A proceeds to Package B.
4. A student who passes Package B stops the Remedial assessment.
5. A student who fails Package B proceeds to Package C.
6. Package C is the final stage.

The passing threshold (**KKM**) is 75.

Package progression must be interpreted in the context of this sequential design. Package B and C are not universally administered, and their response populations are selected through preceding package performance.

Therefore, direct comparisons between packages must account for progression-based selection.

### 3.2 Package Progress Classification

Package progress is determined from the recorded item responses, not from the GetSmart assessment status.

| Condition                                                       | Classification |
| --------------------------------------------------------------- | -------------- |
| All 10 responses are `-`                                        | Not Started    |
| At least one actual response is recorded                        | Started        |
| Response data are inconsistent or cannot be reliably classified | Data Issue     |

The GetSmart status fields, such as `Completed` and `In Progress`, are retained for descriptive context. They are not used to determine whether a package was started or completed.

### 3.3 Package Scoring

Package scores use a fixed denominator of 10 items.

- Correct response = 1.
- Incorrect response = 0.
- Unanswered response (`-`) = 0.
- Package score = number of correct responses divided by 10, multiplied by 100.

$$
\text{Package Score} = \frac{\text{Number of Correct Responses}}{10} \times 100
$$

A package with at least one actual response is considered started and can receive a package score under this rule, even when some items remain unanswered.

This scoring convention preserves a consistent denominator across packages and students. However, it does not distinguish a fully completed package from a partially completed package in the final score.

### 3.4 Terminal Package for RQ1

The terminal Remedial package is the furthest package (A, B, or C) in which a student recorded at least one actual response.

Examples:

| Recorded activity    | Terminal package  |
| -------------------- | ----------------- |
| Package A only       | A                 |
| Packages A and B     | B                 |
| Packages A, B, and C | C                 |
| No package started   | No terminal score |

The terminal score is calculated using the fixed-denominator package scoring rule.

Students with no started Remedial package receive `NA` for the terminal Remedial score.

### 3.5 Adaptive Progression Anomalies

A student who passes an earlier package but has recorded responses in a subsequent package is treated as an adaptive progression anomaly.

The analytical normalization rule is:

- Retain the student's responses from the earliest package that meets the passing criterion.
- Exclude responses from subsequent packages from the analytical dataset.
- Preserve all original responses in the raw imported data.
- Record the normalization in the transformation log and attrition log.
- Retain the affected student IDs and affected packages for traceability.

In the current validated data snapshot, 11 students passed Package A but also had responses recorded in Package B and/or C. Their Package A responses are retained, while their subsequent-package responses are excluded from the analytical dataset.

The original imported data are not deleted or overwritten.

---

## 4. Data Sources and Metadata

### 4.1 Input Data

The primary inputs are Excel (`.xlsx`) files containing Diagnostic and Remedial assessment records.

The files may be organized using different directory structures, including:

- School / class / topic / assessment file.
- School / class / assessment file, with the topic identified in the filename.
- Pilot activity / optional topic directory / assessment file.

The pipeline discovers Excel files recursively under `data/raw/`.

### 4.2 Source Metadata

Each discovered file is assigned metadata to preserve its origin and analytical context.

| Field                  | Description                                            |
| ---------------------- | ------------------------------------------------------ |
| `source_type`          | Source category: `school` or `pilot`                   |
| `source_name`          | School directory name or pilot activity directory name |
| `school`               | Actual school identity, when known                     |
| `analysis_group`       | Class or pilot group, when available                   |
| `topic`                | Assessment topic                                       |
| `attempt`              | `Diagnostic` or `Remedial`                             |
| `source_file`          | Original filename                                      |
| `source_relative_path` | File path relative to the discovery root               |

School identity must not be inferred from an ambiguous pilot activity name.

For pilot data where the actual school identity is unknown, `school` remains `NA`. The activity directory name is retained in `source_name`.

The `analysis_group` field is optional and is not treated as a mandatory class-level analysis variable.

### 4.3 Student Identity

The project uses a globally unique `student_id` as the primary student identifier.

Student identity matching uses the agreed source and name metadata, including:

- `source_type`
- `source_name`
- `analysis_group`
- Normalized student name key

NIS is retained as an identifying attribute when available, but it is not used as the sole global student key.

Ambiguous identities are excluded from the analytical cohort rather than being matched through unsupported assumptions.

All identity exclusions must be documented in the attrition log.

---

## 5. Data Processing Workflow

The pipeline follows a staged and auditable workflow.

### Stage 1 — File Discovery and Inventory

- Recursively discover Excel files under `data/raw/`.
- Extract directory and filename metadata.
- Classify assessment attempts.
- Identify the analytical topic.
- Retain all discovered files in the inventory.
- Filter the analytical workflow to Bilangan Bulat.
- Check inventory completeness and classification consistency.

Files outside the analytical topic are not silently deleted from the inventory.

### Stage 2 — Data Import

Diagnostic and Remedial files are imported separately.

The import process preserves source metadata and original response information.

### Stage 3 — Data Validation

Validation includes:

- Required-column checks.
- Data type checks.
- Missing-value inspection.
- Duplicate-record detection.
- Response coding inspection.
- Student identity matching.
- Diagnostic–Remedial matching.
- Ambiguous identity detection.

Ambiguous student records are excluded from the analytical cohort and recorded in the attrition log.

### Stage 4 — Student ID Construction

The pipeline constructs a student ID registry and assigns globally unique `student_id` values.

The registry preserves the relationship between the source identity fields and the analytical student identifier.

### Stage 5 — Adaptive Progression Audit

The audit evaluates:

- Diagnostic eligibility using KKM = 75.
- Package A, B, and C progress.
- Package-level scores.
- Passing and failing decisions.
- Expected package progression.
- Inconsistent progression records.
- Responses that must be excluded after progression normalization.

The audit produces traceable transformation and attrition records.

### Stage 6 — Dataset Integration

Validated Diagnostic and Remedial records are merged using `student_id`.

Original source data and audit artifacts remain available for traceability.

### Stage 7 — Long-Format Transformation

The pipeline generates three principal analytical datasets:

1. `diagnostic_long`
2. `remedial_long`
3. `student_paired`

The Diagnostic and Remedial datasets are transformed into item-level long format.

The paired dataset contains one record per student and supports RQ1.

### Stage 8 — Analysis Preparation

Analysis-specific inclusion criteria are applied separately for each research question.

The pipeline must not assume that all research questions use the same analytical cohort.

Every exclusion or reduction in sample size must be documented, including:

- The analysis stage.
- The affected research question or dataset.
- The inclusion or exclusion criterion.
- The number of records before and after filtering.
- The number of excluded records.
- Affected student IDs or item observations, where applicable.
- The methodological rationale.

### Stage 9 — Statistical Analysis

The pipeline performs:

- RQ1 paired-score and individual trajectory analysis.
- RQ2 binomial-logit mixed-effects modeling.
- RQ3 random-effect variance and variance-partition analysis.

### Stage 10 — Export and Reporting

The pipeline exports validated datasets, descriptive summaries, analytical results, model objects, diagnostic outputs, and research reports.

All generated outputs must be traceable to their source data and transformation steps.

---

## 6. Analytical Dataset Design

### 6.1 Diagnostic Long Dataset

The Diagnostic long dataset has one row per student per item.

Important fields include:

- `student_id`
- Source and school metadata
- `item`
- Original response
- Response classification
- `correct`
- Diagnostic score
- Diagnostic assessment duration

The Diagnostic assessment contains 15 items per student.

### 6.2 Remedial Long Dataset

The Remedial long dataset has one row per student, package, and item.

Important fields include:

- `student_id`
- Source and school metadata
- `package`
- `item`
- Original response
- Response classification
- `correct`
- `analysis_included`
- Remedial item response duration
- Package progress and audit information

The dataset preserves all three packages, including items that were not attempted.

The `analysis_included` indicator distinguishes observations eligible for item-level modeling from observations retained only for descriptive or audit purposes.

### 6.3 Student Paired Dataset

The student paired dataset contains one record per student.

It includes:

- `student_id`
- Source and school metadata
- Diagnostic score
- Terminal Remedial package
- Terminal Remedial score
- Paired score difference
- Eligibility and cohort information

The score difference is defined as:

$$
\text{Score Change} = \text{Terminal Remedial Score} - \text{Diagnostic Score}
$$

A paired score is available only when both the Diagnostic score and terminal Remedial score are available.

---

## 7. Statistical Modeling

### 7.1 RQ1 — Paired Score Analysis

RQ1 uses student-level paired observations.

The analysis examines the distribution of Diagnostic scores, terminal Remedial scores, and their differences.

The paired cohort is determined by the availability of both scores, not merely by the presence of a student record in both source datasets.

The current validated data snapshot contains 308 students with paired Diagnostic and terminal Remedial scores. This number is data-dependent and must be recalculated whenever the source data or eligibility rules change.

The analysis must report the number of students excluded from paired analysis and the reasons for exclusion.

**Interpretation limitation:** The Diagnostic and Remedial assessments differ in item count and have not been established as psychometrically equivalent. In addition, partially completed terminal packages may receive lower scores because unanswered items count as incorrect. Observed score changes may therefore reflect differences in assessment completion as well as differences in performance.

The analysis must not interpret a score difference as a causal intervention effect.

### 7.2 RQ2 — Binomial Logistic Mixed-Effects Model

The primary item-level model is a binomial-logit GLMM.

- $Y_{ij}$ denotes the correctness of the Remedial response provided by student $i$ to item $j$.
- $X_{1i}$ denotes student $i$'s Diagnostic score.
- $X_{2i}$ denotes student $i$'s Diagnostic assessment duration.
- $X_{3ij}$ denotes the duration of student $i$'s response to Remedial item $j$.
- $u_i$ denotes the random intercept for student $i$.
- $v_j$ denotes the random intercept for item $j$.

The binary outcome is modeled using a generalized linear mixed-effects model (GLMM) with a binomial distribution and logit link:

The model is:

$$
\begin{aligned}
\ln\!\left(\frac{P(Y_{ij}=1)}{1 - P(Y_{ij}=1)}\right) ={}& \beta_0 + \beta_1 X_{1i} + \beta_2 X_{2i} \\
&+ \beta_3 X_{3ij} + u_i + v_j
\end{aligned}
$$

The random effects are assumed to follow normal distributions:

$$
u_i \sim N(0,\sigma_u^2)
$$

$$
v_j \sim N(0,\sigma_v^2)
$$

The student and item random effects are assumed to be independent.

Here, $Y_{ij}$ is a binary outcome:

- $Y_{ij}=1$ indicates a correct Remedial response.
- $Y_{ij}=0$ indicates an incorrect Remedial response.

The fixed-effect coefficients $\beta_1$, $\beta_2$, and $\beta_3$ represent the associations of Diagnostic score, Diagnostic assessment duration, and Remedial item response duration, respectively, with the log-odds of answering a Remedial item correctly.

The random intercepts account for dependence among responses from the same student and variation between items.

The model uses only actual answered responses that satisfy the adaptive audit and analysis inclusion criteria.

Unanswered items are not included as incorrect observations in this item-level model.

Before fitting the model, the analysis must examine:

- Predictor distributions.
- Missingness and valid observation counts.
- Potential outliers.
- Predictor correlation and multicollinearity.
- Appropriate duration transformations.
- Predictor scaling.
- Model convergence.
- Random-effect structure.
- Model fit and diagnostics.

The final model specification must be documented rather than selected solely on the basis of statistical significance.

### 7.3 RQ3 — Random-Effect Variance

RQ3 examines the student and item random effects from the fitted RQ2 model.

The analysis focuses on:

- Student-level random-effect variance.
- Item-level random-effect variance.
- Their relative contributions.
- Appropriate intraclass correlation or variance-partition measures.
- The remaining variation after accounting for fixed predictors.

Where the same model supports both RQ2 and RQ3, the fitted model should be reused. RQ3 should not refit an identical model merely to extract random-effect components.

---

## 8. Missing Data and Response Coding

Missing and unanswered values must be interpreted according to their analytical meaning.

| Data condition                            | Treatment                              |
| ----------------------------------------- | -------------------------------------- |
| Actual correct response                   | `correct = 1`                          |
| Actual incorrect response                 | `correct = 0`                          |
| Unanswered item (`-`) in package scoring  | Count as incorrect                     |
| Unanswered item in item-level GLMM        | Exclude from response-level model      |
| Package with all 10 responses `-`         | Not Started                            |
| Package with at least one actual response | Started                                |
| Structurally unavailable later package    | Retain as unavailable, not incorrect   |
| Ambiguous student identity                | Exclude from analytical cohort and log |
| Invalid or inconsistent record            | Flag for validation and resolution     |

A critical distinction is maintained between:

1. **Scoring treatment:** unanswered items count as incorrect when calculating the fixed-denominator package score.
2. **Modeling treatment:** unanswered items are not actual response observations and are excluded from the item-level GLMM.

The same response must not be interpreted differently without an explicit analytical reason.

---

## 9. Transformation and Attrition Logs

The project maintains explicit records of analytical transformations and exclusions.

### 9.1 Transformation Log

The transformation log documents operations such as:

- Response recoding.
- Metadata normalization.
- Student ID assignment.
- Package status derivation.
- Package score calculation.
- Adaptive progression normalization.
- Analytical inclusion indicators.
- Dataset reshaping.
- Derived variables.

Each transformation should have a traceable identifier, description, affected variables or records, and methodological rationale.

### 9.2 Attrition Log

The attrition log documents all reductions in the analytical sample or observation count.

Examples include:

- Ambiguous identity exclusions.
- Missing Diagnostic scores.
- Missing terminal Remedial scores.
- Failure to meet paired-analysis requirements.
- Adaptive progression exclusions.
- Missing predictors for a specific model.
- Item-level response exclusions.

The attrition log must distinguish student-level exclusions from item-observation exclusions.

Raw imported data must remain intact. Analytical exclusions are implemented through derived datasets and inclusion indicators rather than destructive modification of the source data.

---

## 10. Project Architecture

```text
hierarchical_remedial_analysis/
│
├── main.R
├── README.md
├── .gitignore
├── .Rprofile
├── renv.lock
├── school-remedial-analysis.Rproj
│
├── R/
│   ├── core/
│   │   ├── config.R
│   │   ├── functions_audit.R
│   │   ├── functions_export.R
│   │   ├── functions_import.R
│   │   ├── functions_long.R
│   │   ├── functions_merge.R
│   │   ├── functions_statistics.R
│   │   └── functions_validation.R
│   │
│   ├── analysis/
│   │   ├── functions_analysis_common.R
│   │   ├── functions_export_rq1.R
│   │   ├── functions_export_rq2_rq3.R
│   │   ├── functions_pipeline.R
│   │   ├── functions_preparation.R
│   │   ├── functions_rq1.R
│   │   ├── functions_rq2.R
│   │   ├── functions_rq3.R
│   │   └── functions_visualization_rq1.R
│   │
│   └── models/
│       ├── functions_model_common.R
│       ├── functions_model_rq2.R
│       └── functions_model_rq3.R
│
├── data/
│   ├── raw/
│   ├── interim/
│   └── processed/
│
├── results/
│   ├── diagnostics/
│   ├── figures/
│   │   ├── rq1/
│   │   ├── rq2/
│   │   └── rq3/
│   │
│   ├── models/
│   │   ├── rq2/
│   │   └── rq3/
│   │
│   └── tables/
│       ├── descriptive/
│       ├── rq1/
│       ├── rq2/
│       └── rq3/
│
├── reports/
│   ├── methods/
│   ├── intermediate/
│   ├── final/
│   ├── report_hierarchical.Rmd
│   └── Hierarchical_Report.pdf
│
└── renv/
    ├── activate.R
    └── settings.json
```

### 10.1 Directory Description

| Directory / File           | Description                                                                                          |
| -------------------------- | ---------------------------------------------------------------------------------------------------- |
| `main.R`                   | Main entry point and sole orchestrator of the analysis pipeline.                                     |
| `R/config.R`               | Central project configuration, directory definitions, analysis parameters, and package requirements. |
| `R/functions_import.R`     | Functions for discovering and importing assessment data.                                             |
| `R/functions_validation.R` | Functions for validating imported assessment data.                                                   |
| `R/functions_merge.R`      | Functions for merging Diagnostic and Remedial datasets.                                              |
| `R/functions_audit.R`      | Functions for auditing adaptive progression and data integrity.                                      |
| `R/functions_long.R`       | Functions for transforming assessment datasets into long format.                                     |
| `R/functions_export.R`     | Functions for exporting analysis datasets and outputs.                                               |
| `R/analysis/`              | Analysis-specific functions and shared analysis utilities.                                           |
| `data/raw/`                | Original assessment files.                                                                           |
| `data/interim/`            | Intermediate datasets, audit records, transformation logs, and attrition logs.                       |
| `data/processed/`          | Validated and processed datasets prepared for statistical analysis.                                  |
| `results/diagnostics/`     | Statistical and model diagnostic outputs.                                                            |
| `results/figures/`         | Research figures organized by research question.                                                     |
| `results/models/`          | Fitted statistical models organized by research question.                                            |
| `results/tables/`          | Descriptive and inferential tables organized by research question.                                   |
| `reports/methods/`         | Research methodology documentation.                                                                  |
| `reports/intermediate/`    | Intermediate analytical reports.                                                                     |
| `reports/final/`           | Final research reports.                                                                              |
| `renv/`                    | Project-specific R environment activation and settings.                                              |
| `renv.lock`                | Lockfile recording package versions for reproducibility.                                             |

### 10.2 Pipeline Execution

The analysis pipeline is executed exclusively through `main.R`. Function modules under `R/` provide reusable definitions and are sourced by the main script.

The pipeline covers data discovery and import, validation, dataset merging, adaptive progression auditing, long-format transformation, analysis dataset preparation, statistical analysis, model evaluation, result export, and report generation.

### 10.3 Directory and File Management

- Original assessment files in `data/raw/` are preserved.
- Intermediate and processed datasets are managed separately to maintain data provenance.
- Generated analytical outputs are organized under `results/`.
- The `renv.lock` file is maintained for reproducible package management.
- The `renv/library/` directory is excluded from version control.
- Temporary debugging scripts and modules that have not yet been audited are not considered part of the documented pipeline architecture.

### 10.4 Root `main.R`

`main.R` is the **only pipeline entry point**.

It is responsible for:

1. Loading project configuration.
2. Installing or loading required packages according to project configuration.
3. Sourcing all function modules.
4. Executing the data-processing workflow in the correct order.
5. Executing research-question analyses.
6. Fitting and evaluating statistical models.
7. Saving outputs and reports.

The pipeline is orchestrated from beginning to end in `main.R`.

### 10.5 Data Processing Modules

Modules directly under `R/` contain reusable functions for:

- Import.
- Validation.
- Student matching and merging.
- Adaptive audit.
- Long-format transformation.
- Export.

These modules define functions; they do not independently execute the research pipeline.

### 10.6 Analysis Modules

`R/analysis/` contains research-question-specific analytical functions.

- `functions_analysis_common.R`: shared analytical utilities.
- `functions_rq1.R`: paired-score and individual trajectory analysis.
- `functions_rq2.R`: predictor interpretation, effect summaries, and RQ2 analytical outputs.
- `functions_rq3.R`: random-effect interpretation and RQ3 analytical outputs.

### 10.7 Model Modules

`R/models/` contains model specifications and reusable model-fitting functions.

- `functions_model_common.R`: shared model utilities, fitting checks, convergence checks, and diagnostics.
- `functions_model_rq2.R`: RQ2 GLMM specification and fitting.
- `functions_model_rq3.R`: functions for extracting and evaluating random-effect variation relevant to RQ3.

Model source code is kept separate from fitted model objects.

---

## 11. Running the Pipeline

Run the pipeline from the project root directory.

```r
source("main.R")
```

Alternatively, from a terminal with the project environment configured:

```bash
Rscript main.R
```

The pipeline should be executed from beginning to end. Individual function modules are not intended to serve as independent pipeline entry points.

The project configuration is maintained in `R/config.R`.

Input Excel files must be placed under:

```text
data/raw/
```

The pipeline discovers eligible files recursively.

---

## 12. Dependencies

The project uses R packages for data processing, statistical analysis, visualization, mixed-effects modeling, and output generation.

The current configured package set includes:

- `dplyr`
- `tidyr`
- `readr`
- `readxl`
- `tibble`
- `stringr`
- `forcats`
- `purrr`
- `janitor`
- `skimr`
- `naniar`
- `psych`
- `ggplot2`
- `lme4`
- `lmerTest`
- `performance`
- `parameters`
- `effectsize`
- `emmeans`
- `broom.mixed`
- `writexl`
- `DHARMa`

Package requirements and project settings are maintained in `R/config.R`.

Where `renv` is configured, the project lockfile should be used to reproduce the package environment.

---

## 13. Reproducibility and Data Integrity

The following principles govern the entire workflow:

1. Raw source files are preserved and never overwritten by analytical transformations.
2. Every imported record retains its source provenance.
3. Student identity matching must be traceable.
4. Ambiguous identities are not resolved through unsupported assumptions.
5. Adaptive progression is audited before analytical inclusion.
6. Unanswered, unavailable, and incorrect responses remain distinct concepts.
7. Every derived variable has a documented definition.
8. Every exclusion is recorded in an attrition log.
9. Each research question has explicit analytical inclusion criteria.
10. The number of students and observations is reported separately for each analytical stage.
11. Model specifications, convergence, and diagnostic results are retained.
12. Analytical results must be reproducible from the raw data and the documented pipeline.

The pipeline must not silently discard observations or conceal changes in the analytical cohort.

---

## 14. Interpretation and Limitations

Several methodological considerations are essential when interpreting the results.

### 14.1 Adaptive Selection

Packages B and C are administered only to students who do not meet the passing criterion in preceding packages. Their response populations are therefore selected and are not directly comparable with the population answering Package A.

### 14.2 Partial Package Completion

A package is considered started when at least one actual response is recorded. Package scores nevertheless use a fixed denominator of 10, with unanswered items counted as incorrect.

This approach preserves a consistent denominator but can penalize students who initiated a package without completing all items.

### 14.3 Diagnostic–Remedial Comparability

The Diagnostic assessment contains 15 items, whereas each Remedial package contains 10 items. Psychometric equivalence between these assessments has not been established.

Consequently, Diagnostic–Remedial score differences should not be interpreted as pure changes in mathematical ability.

### 14.4 Non-Causal Interpretation

The study analyzes observed assessment records. Without an appropriate comparison group or experimental design, observed score changes and predictor associations do not establish causal effects.

### 14.5 Model Interpretation

The GLMM accounts for student- and item-level heterogeneity, but its estimates remain conditional on the observed and analytically eligible response data.

Missing responses, adaptive progression, and the selection of students into later packages must be considered when interpreting model results.

---

## 15. Current Analytical Status

The data-processing and long-format transformation stages have been executed and validated on the current source-data snapshot.

The latest validated cohort summary is:

| Cohort category                                    | Students |
| -------------------------------------------------- | -------: |
| Passed Diagnostic (KKM ≥ 75), no Remedial required |       61 |
| Had a Diagnostic score and started Remedial        |      308 |
| No Diagnostic score and did not start Remedial     |       23 |
| Failed Diagnostic but did not start Remedial       |       76 |
| **Total**                                          |  **468** |

The current paired-score cohort for RQ1 consists of **308 students** with both Diagnostic and terminal Remedial scores.

The transformed datasets contain:

| Dataset         |   Rows | Students |
| --------------- | -----: | -------: |
| Diagnostic long |  7,020 |      468 |
| Remedial long   | 14,040 |      468 |
| Student paired  |    468 |      468 |

These figures describe the current validated data snapshot. They are not fixed project constants and must be recalculated whenever input data or analytical rules change.

The data-processing pipeline and long-format validation have been completed. Research-question-specific statistical analysis and model evaluation are subsequent stages of the project.

---

## 16. Development Principles

Development follows an incremental, modular approach.

- Implement and validate one processing or analysis stage at a time.
- Keep reusable function definitions inside their designated modules.
- Add each completed stage to the orchestration sequence in `main.R`.
- Avoid duplicating model fitting when an existing fitted model supports multiple research questions.
- Preserve source data and maintain transformation and attrition records.
- Validate changes by running the complete pipeline from the project root.
- Keep the documentation synchronized with the actual implementation and methodological decisions.

The GitHub repository serves as a version-control reference. Development and code modifications are performed in the local project clone.

---

## 17. Project Repository

Repository: [panda-67/hierarchical_remedial_analysis](https://github.com/panda-67/hierarchical_remedial_analysis)

The project is developed as a reproducible R research pipeline for analyzing Diagnostic and adaptive Remedial assessment data in the Bilangan Bulat topic.
