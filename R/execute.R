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
#' @param runCohorts,runDerivedCohorts Step selectors (default TRUE)
#' @param runCharacterizationBase,runCharacterizationDerived Characterization
#'   selectors for base (+age75+) vs derived-only cohorts (default TRUE)
#' @param runConceptDiagnostics Separate concept-based diagnostics run on base
#'   cohorts (index-event breakdown, inclusion stats, source concepts, orphan
#'   concepts), merged into the shiny-app zip (default TRUE)
#' @param runIncidenceRates,runIncidenceRatesTreatmentInitiation IR selectors
#'   for clinical outcomes vs treatment initiation (default TRUE)
#' @param runTimeToEvent,runTimeToEventTreatmentInitiation TTE selectors for
#'   clinical outcomes vs treatment initiation (default TRUE)
#' @param ageBreaks Custom age-group breaks for IR/TTE stratification, set from
#'   extras/codeToRun*.R; NULL = core default 10-year bands
#' @param ... Reserved
#' @export
execute <- function(config, deathCohortId = NULL, withoutPCa = TRUE, incremental = TRUE,
                    runCohorts = TRUE, runDerivedCohorts = TRUE,
                    runCharacterizationBase = TRUE, runCharacterizationDerived = TRUE,
                    runConceptDiagnostics = TRUE,
                    runIncidenceRates = TRUE, runIncidenceRatesTreatmentInitiation = TRUE,
                    runTimeToEvent = TRUE, runTimeToEventTreatmentInitiation = TRUE,
                    ageBreaks = NULL, ...) {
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
    # small-cell suppression: never report counts below config$minCellCount
    derivedCounts <- UEHCoreAnalytics::suppressSmallCells(
      derivedCounts, countColumns = c("cohortEntries", "cohortSubjects"),
      minCellCount = config$minCellCount)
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
  # Overlap = clinical outcome cohorts only: exclude any outcome id that is
  # also a target (treatment-initiation rows use treatments 1929-1935 as
  # outcomes, and those must not collide with the characterized base pool):
  irPlan <- readr::read_csv(system.file("settings", irFile, package = "RQ6SAT4Pioneer"),
                            show_col_types = FALSE)
  outcomeCohortIds <- setdiff(unique(irPlan$outcome_id), unique(irPlan$target_id))
  baseOnlyFile <- paste0("CohortsToCreate_base", suffix, ".csv")
  treatmentBaseIds <- readr::read_csv(
    system.file("settings", baseOnlyFile, package = "RQ6SAT4Pioneer"),
    show_col_types = FALSE)$cohortId
  # pure age-75+ subcohorts only (one per base cohort) - NOT the
  # age-75+ x index-year cross cohorts (those contain YEAR in `where`)
  age75Ids <- spec$cohortId[spec$binType == "AGE" & spec$binLo == 75 & !grepl("YEAR", spec$where)]

  if (runCharacterizationBase) {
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
                                                runBreakdownIndexEvents = TRUE,
                                                runCohortRelationship = TRUE)
  }

  # Concept-based diagnostics as a SEPARATE run on base cohorts only (real
  # Circe JSON - derived cohorts force these off in a shared call), exported
  # to their own subfolder, then merged into the shiny-app zip:
  if (runConceptDiagnostics) {
    cdDir <- file.path(config$outputFolder, "baselineCharacteristics_conceptDiagnostics")
    UEHCoreAnalytics::runCharacterizationAnalyses(config, studyPackage = "RQ6SAT4Pioneer",
                                                  cohortIds = treatmentBaseIds,
                                                  excludeCohortIds = NULL,
                                                  settingsFile = "CharacterizationSettings.csv",
                                                  cohortsToCreateFile = baseOnlyFile,
                                                  runTemporalCohortCharacterization = FALSE,
                                                  runBreakdownIndexEvents           = TRUE,
                                                  runInclusionStatistics            = TRUE,
                                                  runIncludedSourceConcepts         = TRUE,
                                                  runOrphanConcepts                 = TRUE,
                                                  runVisitContext                   = FALSE,
                                                  runCohortRelationship             = FALSE,
                                                  runIncidenceRate                  = FALSE,
                                                  runTimeSeries                     = FALSE,
                                                  exportSubFolder                   = "baselineCharacteristics_conceptDiagnostics")
    # additional command: include these results in the zip used by the
    # characterization shiny app (launchDiagnosticsExplorer)
    zipFile <- file.path(config$outputFolder, "baselineCharacteristics",
                         paste0("Results_", config$databaseId, ".zip"))
    if (file.exists(zipFile) && dir.exists(cdDir)) {
      utils::zip(zipFile, list.files(cdDir, pattern = "\\.csv$", full.names = TRUE), flags = "-j")
      ParallelLogger::logInfo("Concept-diagnostics results added to zip: ", zipFile)
    } else {
      ParallelLogger::logWarn("Zip merge skipped: ", zipFile, " or ", cdDir, " missing")
    }
  }

  # Characterization of DERIVED subcohorts only (base cohorts excluded),
  # restricted to demographics age + index-day (day 0) events via
  # CharacterizationSettings_derived.csv:
  if (runCharacterizationDerived) {
  UEHCoreAnalytics::runCharacterizationAnalyses(config, studyPackage = "RQ6SAT4Pioneer",
                                                cohortIds = NULL,
                                                excludeCohortIds = baseCohortIds,
                                                settingsFile = "CharacterizationSettings_derived.csv",
                                                cohortsToCreateFile = cohortsFile,
                                                derivedCohortsFile = derivedFile,
                                                derivedCohortTable = "cohort_derived",
                                                runTemporalCohortCharacterization = TRUE,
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
  # Treatment-initiation plan (target = base PCa cohort, outcomes = first-line
  # treatment cohorts, episodic), selector-aware:
  tiFile <- paste0("IRsettings_treatmentInitiation", suffix, ".csv")

  if (runIncidenceRates) {
    UEHCoreAnalytics::runIncidenceRates(config, studyPackage = "RQ6SAT4Pioneer",
                                        settingsFile = irFile,
                                        stratifyBy = c("ageGroup", "charlson"),
                                        ageBreaks = ageBreaks)
  }

  if (runIncidenceRatesTreatmentInitiation) {
    UEHCoreAnalytics::runIncidenceRates(config, studyPackage = "RQ6SAT4Pioneer",
                                        settingsFile = tiFile,
                                        stratifyBy = c("ageGroup", "charlson"),
                                        ageBreaks = ageBreaks,
                                        exportSubFolder = "incidenceRates_treatmentInitiation")
  }

  if (runTimeToEvent) {
    UEHCoreAnalytics::runTimeToEvent(config, studyPackage = "RQ6SAT4Pioneer",
                                     settingsFile = irFile,
                                     runAalenJohansen = FALSE,
                                     stratifyBy = c("ageGroup", "charlson"),
                                     ageBreaks = ageBreaks)
  }

  if (runTimeToEventTreatmentInitiation) {
    UEHCoreAnalytics::runTimeToEvent(config, studyPackage = "RQ6SAT4Pioneer",
                                     settingsFile = tiFile,
                                     runAalenJohansen = FALSE,
                                     stratifyBy = c("ageGroup", "charlson"),
                                     ageBreaks = ageBreaks,
                                     exportSubFolder = "timeToEvent_treatmentInitiation")
  }

  #UEHCoreAnalytics::runTimeDistributionAnalysis(config, studyPackage = "RQ6SAT4Pioneer")
}
