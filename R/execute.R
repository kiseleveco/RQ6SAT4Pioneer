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
execute <- function(config, deathCohortId = NULL, withoutPCa = TRUE, incremental = TRUE, ...) {
  suffix <- if (isTRUE(withoutPCa)) "_withoutPCa" else ""
  cohortsFile <- paste0("CohortsToCreate", suffix, ".csv")
  derivedFile <- paste0("DerivedCohorts", suffix, ".csv")

  UEHCoreAnalytics::generateStudyCohorts(config, studyPackage = "RQ6SAT4Pioneer",
                                         settingsFileName = cohortsFile,
                                         incremental = incremental, includeCohortStats = TRUE)

  # Subcohorts by index year and age at index, declared in the derived-cohort
  # CSV (no study SQL):
  derivedCounts <- UEHCoreAnalytics::createDerivedCohorts(config, studyPackage = "RQ6SAT4Pioneer",
                                                           derivedCohortTable = "cohort_derived",
                                                           derivedCohortsFile = derivedFile,
                                                           cohortsToCreateFile = cohortsFile,
                                                           appendToBase = TRUE)

  # Annotate the counts with each derived cohort's index-year / age bin,
  # parsed from the DerivedCohorts definition (where = YEAR(lo,hi) / AGE(lo,hi)):
  spec <- readr::read_csv(system.file("settings", derivedFile, package = "RQ6SAT4Pioneer"),
                          show_col_types = FALSE)
  bin  <- regmatches(spec$where, regexpr("(YEAR|AGE)\\([0-9]+,[0-9]+\\)", spec$where))
  inner <- sub("\\)$", "", sub(".*\\(", "", bin))   # "1971,1980"
  spec$binType <- sub("\\(.*", "", bin)
  spec$binLo   <- as.integer(sub(",.*", "", inner))
  spec$binHi   <- as.integer(sub(".*,", "", inner))
  spec$indexYear <- ifelse(spec$binType == "YEAR", paste0(spec$binLo, "-", spec$binHi), NA_character_)
  spec$ageGroup  <- ifelse(spec$binType == "AGE",  paste0(spec$binLo, "-", spec$binHi), NA_character_)
  derivedCounts <- dplyr::left_join(
    derivedCounts,
    spec[, c("cohortId", "cohortName", "anchorCohortId", "indexYear", "ageGroup")],
    by = c("cohortId" = "cohortId"))

  derivedOutPath <- paste0(config$outputFolder, "/DerivedCohortsCounts.csv")

  write.csv(derivedCounts, derivedOutPath)
  ParallelLogger::logInfo(paste0("Derived cohort counts written to:", derivedOutPath))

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

  # Characterization of DERIVED subcohorts only (base cohorts excluded),
  # restricted to demographics age + index-day (day 0) events via
  # CharacterizationSettings_derived.csv:
  UEHCoreAnalytics::runCharacterizationAnalyses(config, studyPackage = "RQ6SAT4Pioneer",
                                                cohortIds = NULL,
                                                excludeCohortIds = baseCohortIds,
                                                settingsFile = "CharacterizationSettings_derived.csv",
                                                derivedCohortsFile = derivedFile,
                                                derivedCohortTable = "cohort_derived",
                                                runTemporalCohortCharacterization = FALSE,
                                                runBreakdownIndexEvents           = TRUE,
                                                runInclusionStatistics            = FALSE,
                                                runIncludedSourceConcepts         = FALSE,
                                                runVisitContext                   = FALSE,
                                                runCohortRelationship             = TRUE,
                                                runIncidenceRate                  = FALSE,
                                                runOrphanConcepts                 = FALSE,
                                                runTimeSeries                     = FALSE)

  #UEHCoreAnalytics::runIncidenceRates(config, studyPackage = "RQ6SAT4Pioneer",
  #                                    stratifyBy = c("sex", "ageGroup", "charlson", "comorbidity"))

  #UEHCoreAnalytics::runTimeToEvent(config, studyPackage = "RQ6SAT4Pioneer",
  #                                 runAalenJohansen = TRUE,
  #                                 competingRiskCohortId = deathCohortId)

  #UEHCoreAnalytics::runTimeDistributionAnalysis(config, studyPackage = "RQ6SAT4Pioneer")
}
