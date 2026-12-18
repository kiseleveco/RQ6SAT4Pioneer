#!/usr/bin/env Rscript
# ==============================================================================
# insertCustomConcepts.R
#
# Standalone utility: scans all cohort JSON files in inst/cohorts/ and inserts
# custom concepts (Domain "Procedure") into the named concept sets.
# Idempotent: a concept is only added if its CONCEPT_ID is not already present
# in that concept set.
#
# Usage:
#   Rscript extras/insertCustomConcepts.R [path/to/cohorts/dir]
# Default dir: ../inst/cohorts relative to this script.
# ==============================================================================

args <- commandArgs(trailingOnly = TRUE)
scriptDir <- dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)))
cohortsDir <- if (length(args) >= 1) args[1] else file.path(scriptDir, "..", "inst", "cohorts")

if (!dir.exists(cohortsDir)) stop("Cohorts directory not found: ", cohortsDir)

# concept set name -> custom concepts to insert (CONCEPT_ID, CONCEPT_NAME)
conceptSetsToFill <- list(
  "[Localized PCa] Radiotherapy - OPTIMIZED v3" = list(
    c(2000000020, "Radiotherapy, Other"),
    c(2000000019, "Adjuvant radiotherapy")
  ),
  "[SAT4] Prostatectomy 2" = list(
    c(2000000018, "Surgical endocrine therapy")
  ),
  "[SAT4] ADT Drugs + Procedure" = list(
    c(2000000017, "Pharmacological endocrine therapy")
  )
)

makeItem <- function(conceptId, conceptName) {
  list(
    concept = list(
      CONCEPT_ID                 = as.integer(conceptId),
      CONCEPT_NAME               = conceptName,
      STANDARD_CONCEPT           = "C",
      STANDARD_CONCEPT_CAPTION   = "Custom",
      INVALID_REASON             = NA_character_,
      INVALID_REASON_CAPTION     = NA_character_,
      CONCEPT_CODE               = as.character(conceptId),
      DOMAIN_ID                  = "Procedure",
      VOCABULARY_ID              = "Custom",
      CONCEPT_CLASS_ID           = "Custom"
    ),
    isExcluded       = FALSE,
    includeDescendants = FALSE,
    includeMapped    = FALSE
  )
}

files <- list.files(cohortsDir, pattern = "\\.json$", full.names = TRUE)
message("Scanning ", length(files), " cohort JSON file(s) in ", normalizePath(cohortsDir))

totalInserted <- 0L
for (f in files) {
  cohort <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  sets <- cohort$ConceptSets
  if (is.null(sets)) sets <- cohort$expression$ConceptSets
  if (is.null(sets)) {
    warning("No ConceptSets in ", basename(f), " - skipped")
    next
  }
  insertedHere <- 0L
  for (setName in names(conceptSetsToFill)) {
    idx <- which(vapply(sets, function(s) identical(s$name, setName), logical(1)))
    if (length(idx) == 0) {
      warning(basename(f), ": concept set not found: '", setName, "'")
      next
    }
    existingIds <- vapply(sets[[idx]]$expression$items,
                           function(it) as.integer(it$concept$CONCEPT_ID), integer(1))
    for (cc in conceptSetsToFill[[setName]]) {
      if (as.integer(cc[1]) %in% existingIds) next  # already present
      sets[[idx]]$expression$items <- c(sets[[idx]]$expression$items,
                                        list(makeItem(cc[1], cc[2])))
      insertedHere <- insertedHere + 1L
      message("  ", basename(f), " -> '", setName, "' + ", cc[1], " (", cc[2], ")")
    }
  }
  if (insertedHere > 0) {
    cohort$ConceptSets <- sets
    jsonlite::write_json(cohort, f, auto_unbox = TRUE, pretty = TRUE, na = "null")
  }
  totalInserted <- totalInserted + insertedHere
}
message("Done. Inserted ", totalInserted, " concept item(s) across ", length(files), " file(s).")
