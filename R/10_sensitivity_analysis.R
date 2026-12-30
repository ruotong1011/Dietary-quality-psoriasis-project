# 10_sensitivity_analysis.R
# Run after the main models. Each definition starts with dietaryscore.all from 03.

reporting.source <- read.csv(file.path(raw_dir, "basic files/reporting source.csv"))
source_type <- reporting.source$Source.of.report.of.L40..psoriasis.
stopifnot("Participant.ID" %in% names(reporting.source), "Self-report only" %in% source_type)

# Sources excluded in each analysis ----
self_only <- "Self-report only"
any_self <- c(self_only, "Self-report and other source(s)")
hospital_primary <- c(any_self, "Primary care and other source(s)",
                      "Hospital admissions data and other source(s)")
exclusions <- list(exclude_self_only = self_only, exclude_any_self = any_self,
                   hospital_primary_only = hospital_primary)

# Main cohort counts ----
main_data <- dietaryscorewithhealth
main_counts <- data.frame(
  definition = "main", n = nrow(main_data), cases = sum(main_data$event),
  controls = sum(main_data$event == 0), person_years = sum(main_data$survival.time)
)
cohort_counts <- main_counts

# Repeat follow-up, covariate preparation and Cox models ----
for (analysis_name in names(exclusions)) {
  excluded_ids <- reporting.source$Participant.ID[source_type %in% exclusions[[analysis_name]]]
  table_dir <- file.path("results/tables", analysis_name)
  dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)

  source("R/04_survival_and_covariates.R")
  cohort_counts <- rbind(cohort_counts, data.frame(
    definition = analysis_name, n = nrow(dietaryscorewithhealth),
    cases = sum(dietaryscorewithhealth$event),
    controls = sum(dietaryscorewithhealth$event == 0),
    person_years = sum(dietaryscorewithhealth$survival.time)
  ))
  write.csv(cohort_counts, "results/tables/cohort_counts.csv", row.names = FALSE)

  if (tail(cohort_counts$controls, 1) != main_counts$controls) {
    warning("Review control counts for ", analysis_name, " before interpreting estimates.")
  }
  source("R/06_cox_models.R")
  # To run additional analyses for each definition, use the relevant lines below.
  # source("R/08_genetic_interaction.R")
  # source("R/09_mediation_analysis.R")
}

# Restore the main analysis objects and output directory ----
analysis_name <- "main"
excluded_ids <- character(0)
table_dir <- "results/tables"
source("R/04_survival_and_covariates.R")
source("R/06_cox_models.R")
cohort_counts
