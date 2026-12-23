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
#' @param incremental If TRUE (default), reuse existing cohort/derived-cohort
#'   rows (incremental cohort generation, no delete of existing derived rows);
#'   if FALSE, full rebuild
#' @param runCohorts,runDerivedCohorts,runCharacterization,runIncidenceRates,runTimeToEvent
#'   Step selectors (default TRUE), set from extras/codeToRun*.R; FALSE skips
#'   that step
#' @param ageBreaks Custom age-group breaks for IR/TTE stratification, set from
#'   extras/codeToRun*.R; NULL = core default 10-year bands
#' @param ... Reserved
#' @export
execute <- function(config, deathCohortId = NULL, withoutPCa = TRUE, incremental = TRUE,
                    runCohorts = TRUE, runDerivedCohorts = TRUE, runCharacterization = TRUE,
                    runIncidenceRates = TRUE, runTimeToEvent = TRUE, ageBreaks = NULL, ...) {
  suffix <- if (isTRUE(withoutPCa)) "_withoutPCa" else ""
  cohortsFile <- paste0("CohortsToCreate", suffix, ".csv")
  derivedFile <- paste0("DerivedCohorts", suffix, ".csv")

  if (runCohorts) {
    UEHCoreAnalytics::generateStudyCohorts(config, studyPackage = "RQ6SAT4Pioneer",
                                           settingsFileName = cohortsFile,
                                           incremental = incremental, includeCohortStats = TRUE)
  }

  # Derived-cohort spec is always read (needed for age-75+ ids below); the
  # build itself is guarded by runDerivedCohorts:
  spec <- readr::read_csv(system.file("settings", derivedFile, package = "RQ6SAT4Pioneer"),
                          show_col_types = FALSE)
  bin  <- regmatches(spec$where, regexpr("(YEAR|AGE)\\([0-9]+,[0-9]+\\)", spec$where))
  inner <- sub("\\)$", "", sub(".*\\(", "", bin))   # "1971,1980"
  spec$binType <- sub("\\(.*", "", bin)
  spec$binLo   <- as.integer(sub(",.*", "", inner))
  spec$binHi   <- as.integer(sub(".*,", "", inner))
  spec$indexYear <- ifelse(spec$binType == "YEAR", paste0(spec$binLo, "-", spec$binHi), NA_character_)
  spec$ageGroup  <- ifelse(spec$binType == "AGE",  paste0(spec$binLo, "-", spec$binHi), NA_character_)

  if (runDerivedCohorts) {
    # Subcohorts by index year and age at index, declared in the derived-cohort
    # CSV (no study SQL):
    derivedCounts <- UEHCoreAnalytics::createDerivedCohorts(config, studyPackage = "RQ6SAT4Pioneer",
                                                             derivedCohortTable = "cohort_derived",
                                                             derivedCohortsFile = derivedFile,
                                                             cohortsToCreateFile = cohortsFile,
                                                             appendToBase = TRUE,
                                                             deleteExisting = !incremental)
    # Annotate the counts with each derived cohort's index-year / age bin:
    derivedCounts <- dplyr::left_join(
      derivedCounts,
      spec[, c("cohortId", "cohortName", "anchorCohortId", "indexYear", "ageGroup")],
      by = c("cohortId" = "cohortId"))
    derivedOutPath <- paste0(config$outputFolder, "/DerivedCohortsCounts.csv")
    write.csv(derivedCounts, derivedOutPath)
    ParallelLogger::logInfo(paste0("Derived cohort counts written to:", derivedOutPath))
  }

  # IR/TTE plan file (also defines the outcome cohorts used below):
  irFile <- paste0("IRsettings", suffix, ".csv")

  # First characterization: BASE treatment cohorts + age-75+ derived subcohorts.
  # TTE/IR outcome cohorts are NOT characterized - they are added only as
  # overlap covariates (analysis id 973) via overlapCohortIds. A base-only
  # CohortsToCreate file is used so the outcome ids do not collide with the
  # characterized pools.
  baseCohortIds <- readr::read_csv(
    system.file("settings", cohortsFile, package = "RQ6SAT4Pioneer"),
    show_col_types = FALSE)$cohortId
  outcomeCohortIds <- unique(readr::read_csv(
    system.file("settings", irFile, package = "RQ6SAT4Pioneer"),
    show_col_types = FALSE)$outcome_id)
  baseOnlyFile <- paste0("CohortsToCreate_base", suffix, ".csv")
  treatmentBaseIds <- readr::read_csv(
    system.file("settings", baseOnlyFile, package = "RQ6SAT4Pioneer"),
    show_col_types = FALSE)$cohortId
  age75Ids <- spec$cohortId[spec$binType == "AGE" & spec$binLo == 75]

  if (runCharacterization) {
  UEHCoreAnalytics::runCharacterizationAnalyses(config, studyPackage = "RQ6SAT4Pioneer",
                                                cohortIds = c(treatmentBaseIds, age75Ids),
                                                excludeCohortIds = NULL,
                                                settingsFile = "CharacterizationSettings.csv",
                                                cohortsToCreateFile = baseOnlyFile,
                                                derivedCohortsFile = derivedFile,
                                                derivedCohortTable = "cohort_derived",
                                                overlapCohortPackage = "RQ6SAT4Pioneer",
                                                overlapCohortIds = outcomeCohortIds,
                                                generateOverlapCohorts = FALSE,
                                                runCohortRelationship = TRUE)

  # Characterization of DERIVED subcohorts only (base cohorts excluded),
  # restricted to demographics age + index-day (day 0) events via
  # CharacterizationSettings_derived.csv:
  UEHCoreAnalytics::runCharacterizationAnalyses(config, studyPackage = "RQ6SAT4Pioneer",
                                                cohortIds = NULL,
                                                excludeCohortIds = baseCohortIds,
                                                settingsFile = "CharacterizationSettings_derived.csv",
                                                cohortsToCreateFile = cohortsFile,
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
                                                runTimeSeries                     = FALSE,
                                                exportSubFolder                   = "baselineCharacteristics_derived")
  }

  # Incidence rates and time-to-event: targets = base cohorts + age-75+
  # derived subcohorts; outcomes (episodic/chronic) from the IRsettings plan
  # (irFile defined above, next to the outcome cohort ids).
  if (runIncidenceRates) {
    UEHCoreAnalytics::runIncidenceRates(config, studyPackage = "RQ6SAT4Pioneer",
                                        settingsFile = irFile,
                                        stratifyBy = c("ageGroup", "charlson"),
                                        ageBreaks = ageBreaks)
  }

  if (runTimeToEvent) {
    UEHCoreAnalytics::runTimeToEvent(config, studyPackage = "RQ6SAT4Pioneer",
                                     settingsFile = irFile,
                                     runAalenJohansen = FALSE,
                                     stratifyBy = c("ageGroup", "charlson"),
                                     ageBreaks = ageBreaks)
  }

  #UEHCoreAnalytics::runTimeDistributionAnalysis(config, studyPackage = "RQ6SAT4Pioneer")
}
