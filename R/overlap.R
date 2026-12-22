# Helper used by UEHCoreAnalytics::runCharacterizationAnalyses() when
# overlapCohortPackage = "RQ6SAT4Pioneer": builds a CohortGenerator-style
# cohort definition set for the study's own cohorts (e.g. the TTE outcome
# cohorts, which are used only as overlap covariates, analysis id 973).
# Not exported; called via getFromNamespace() by the core.
getPlCohortDefinitionSet <- function(cohortIds = NULL) {
  ctc <- rbind(
    readr::read_csv(system.file("settings", "CohortsToCreate.csv", package = "RQ6SAT4Pioneer"),
                    show_col_types = FALSE),
    readr::read_csv(system.file("settings", "CohortsToCreate_withoutPCa.csv", package = "RQ6SAT4Pioneer"),
                    show_col_types = FALSE))
  ctc <- ctc[!duplicated(ctc$cohortId), ]
  if (!is.null(cohortIds)) ctc <- ctc[ctc$cohortId %in% cohortIds, , drop = FALSE]
  if (nrow(ctc) == 0) return(ctc[0, ])
  sql <- vapply(ctc$cohortId, function(id) {
    p <- system.file("sql", "sql_server", paste0(id, ".sql"), package = "RQ6SAT4Pioneer")
    if (nzchar(p)) paste(readLines(p, warn = FALSE), collapse = "\n") else ""
  }, character(1))
  js <- vapply(ctc$cohortId, function(id) {
    p <- system.file("cohorts", paste0(id, ".json"), package = "RQ6SAT4Pioneer")
    if (nzchar(p)) paste(readLines(p, warn = FALSE), collapse = "\n") else ""
  }, character(1))
  data.frame(cohortId = as.integer(ctc$cohortId),
             cohortName = ctc$cohort_name,
             sql = sql, json = js, stringsAsFactors = FALSE)
}
