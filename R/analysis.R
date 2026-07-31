# Load configuration
source("R/config.R")

# Install & Load Packages
installed <- rownames(installed.packages())

for (pkg in REQUIRED_PACKAGES) {
  if (!pkg %in% installed) {
    install.packages(pkg)
  }

  library(pkg, character.only = TRUE)
}

# Load Functions
source("R/functions_import.R")
source("R/functions_validation.R")
source("R/functions_merge.R")
source("R/functions_long.R")
source("R/functions_validate_long.R")
source("R/functions_hierarchial.R")
source("R/functions_export.R")


# source("R/functions_cleaning.R")
# source("R/functions_statistics.R")
# source("R/functions_multilevel.R")

data_raw <- import_all()

validation <- validate_all(data_raw)

print_validation_report(validation)

merged <- merge_all(data_raw)

master <- merged$master

print(merged$report)

export_dataset(master, "master")

data_long <- make_analysis_dataset(merged)

report <- validate_long_dataset(data_long)

print_long_validation(report)

export_dataset(data_long, "master_long")

growth_data <-
  data_long |>
  prepare_multilevel_data()

remedial_data <-
  data_long |>
  dplyr::filter(
    attempt == "Remedial1"
  )

############################################################
# HIERARCHICAL ANALYSIS
############################################################

cat("\n")
cat("===============================\n")
cat("HIERARCHICAL ANALYSIS\n")
cat("===============================\n")

## ------------------------------------------------------------------------
## Prepare data
## ------------------------------------------------------------------------

analysis_data <- prepare_multilevel_data(data_long)

## ------------------------------------------------------------------------
## Hierarchy summary
## ------------------------------------------------------------------------

hierarchy <- hierarchy_summary(analysis_data)

cat("\nHierarchy Summary\n")
print(hierarchy)

## ------------------------------------------------------------------------
## Model 0 : Null Model
## ------------------------------------------------------------------------

cat("\nFitting Null Model ...\n")

model_null <- fit_null_model(growth_data)

print(summary(model_null))

## ------------------------------------------------------------------------
## Model 1 : Attempt Model
## ------------------------------------------------------------------------

cat("\nFitting Attempt Model ...\n")

model_attempt <- fit_attempt_model(growth_data)

print(summary(model_attempt))

anova(
  model_null,
  model_attempt,
  test = "Chisq"
)

## ------------------------------------------------------------------------
## Model 2 : Learning Model
## ------------------------------------------------------------------------

cat("\nFitting Learning Model ...\n")

model_learning <- fit_learning_model(growth_data)

print(summary(model_learning))

anova(
  model_attempt,
  model_learning,
  test = "Chisq"
)

## ------------------------------------------------------------------------
## Model 3 : Growth Model
## ------------------------------------------------------------------------

cat("\nFitting Growth Model ...\n")

model_growth <- fit_growth_model(growth_data)

print(summary(model_growth))

anova(
  model_learning,
  model_growth,
  test = "Chisq"
)

## ------------------------------------------------------------------------
## Model 4 : Full Model
## ------------------------------------------------------------------------

cat("\nFitting Full Model ...\n")

model_full <- fit_full_model(remedial_data)

print(summary(model_full))

anova(
  model_growth,
  model_full,
  test = "Chisq"
)

dir.create("results", showWarnings = FALSE)

save(
  hierarchy,
  model_null,
  model_attempt,
  model_learning,
  model_growth,
  model_full,
  file = "results/workspace.RData"
)

rmarkdown::render(
  "reports/report_hierarchical.Rmd",
  output_file = "../report/Hierarchical_Report.pdf"
)

## ------------------------------------------------------------------------
## Save models
## ------------------------------------------------------------------------

dir.create(
  "results/models",
  recursive = TRUE,
  showWarnings = FALSE
)

save_model(
  model_null,
  "results/models/model_null.rds"
)

save_model(
  model_attempt,
  "results/models/model_attempt.rds"
)

save_model(
  model_learning,
  "results/models/model_learning.rds"
)

save_model(
  model_growth,
  "results/models/model_growth.rds"
)

save_model(
  model_full,
  "results/models/model_full.rds"
)

cat("\n")
cat("===============================\n")
cat("HIERARCHICAL ANALYSIS FINISHED\n")
cat("===============================\n")
