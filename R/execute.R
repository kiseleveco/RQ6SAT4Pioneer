#' Execute the RQ6SAT4Pioneer study
#'
#' The only orchestration entry point: reads inst/settings/*.csv and calls
#' UEHCoreAnalytics core functions. Site-specific values come in via
#' codeToRun.R (e.g. deathCohortId), never via hard-coded edits here.
#'
#' @param config A validated config from UEHCoreAnalytics::createCoreConfig()
#' @param deathCohortId Cohort id of the competing-risk (death) cohort for
#'   Aalen-Johansen, passed from extras/codeToRun.R
#' @param withoutPCa Selector passed from extras/codeToRun.R: TRUE runs the
#'   "_withoutPCa" settings files, FALSE runs the untagged ones
#' @param ... Reserved
#' @export
execute <- function(config, deathCohortId = NULL, withoutPCa = TRUE, ...) {
  suffix <- if (isTRUE(withoutPCa)) "_withoutPCa" else ""
  cohortsFile <- paste0("CohortsToCreate", suffix, ".csv")
  derivedFile <- paste0("DerivedCohorts", suffix, ".csv")

  UEHCoreAnalytics::generateStudyCohorts(config, studyPackage = "RQ6SAT4Pioneer",
                                         settingsFileName = cohortsFile,
                                         incremental = TRUE, includeCohortStats = TRUE)

  # Subcohorts by index year and age at index, declared in the derived-cohort
  # CSV (no study SQL):
  UEHCoreAnalytics::createDerivedCohorts(config, studyPackage = "RQ6SAT4Pioneer",
                                         derivedCohortTable = "cohort_derived",
                                         derivedCohortsFile = derivedFile,
                                         cohortsToCreateFile = cohortsFile,
                                         appendToBase = TRUE)

  # Characterization of BASE cohorts only (derived subcohorts excluded by
  # passing explicit base cohortIds and no derivedCohortsFile). Measurement
  # values enabled via inst/settings/CharacterizationSettings.csv.
  baseCohortIds <- readr::read_csv(
    system.file("settings", cohortsFile, package = "RQ6SAT4Pioneer"),
    show_col_types = FALSE)$cohortId

  UEHCoreAnalytics::runCharacterizationAnalyses(config, studyPackage = "RQ6SAT4Pioneer",
                                                cohortIds = baseCohortIds,
                                                excludeCohortIds = NULL,
                                                settingsFile = "CharacterizationSettings.csv")

  #UEHCoreAnalytics::runIncidenceRates(config, studyPackage = "RQ6SAT4Pioneer",
  #                                    stratifyBy = c("sex", "ageGroup", "charlson", "comorbidity"))

  #UEHCoreAnalytics::runTimeToEvent(config, studyPackage = "RQ6SAT4Pioneer",
  #                                 runAalenJohansen = TRUE,
  #                                 competingRiskCohortId = deathCohortId)

  #UEHCoreAnalytics::runTimeDistributionAnalysis(config, studyPackage = "RQ6SAT4Pioneer")
}
