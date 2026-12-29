# ==============================================================================
# RQ6SAT4Pioneer - HZDR execution script
#
# Runs the study on the HZDR infrastructure over all HZDR databases.
# Fill in site-specific parameters, then source this file.
# ==============================================================================
library(RQ6SAT4Pioneer)

# ------------------------------------------------------------------------------
# 1. Site-specific database connection
# ------------------------------------------------------------------------------
# Credentials are NOT stored in this file. db_user / db_pass come from
# ../credentials.r, which lives outside the repository and is never committed.
# Set DB_USER / DB_PASSWORD environment variables to override them.
source("../credentials.r")

connectionDetails <- DatabaseConnector::createConnectionDetails(
  dbms = Sys.getenv("DBMS"),
  user = Sys.getenv("DB_USER", unset = db_user),
  password = Sys.getenv("DB_PASSWORD", unset = db_pass),
  server = Sys.getenv("DB_SERVER"),
  port = Sys.getenv("DB_PORT"),
  pathToDriver = Sys.getenv("DATABASECONNECTOR_JAR_FOLDER")
)

# ------------------------------------------------------------------------------
# 2. Run options
# ------------------------------------------------------------------------------
# Per-CDM selector: for each CDM, whether to run the "_withoutPCa" file set
# (CohortsToCreate_withoutPCa.csv / DerivedCohorts_withoutPCa.csv) or the
# untagged one (CohortsToCreate.csv / DerivedCohorts.csv).
#   TRUE  -> "_withoutPCa" files
#   FALSE -> untagged files
# Fill in one entry per CDM in the loop below:
runWithoutPCa <- c(
  active_biotech        = TRUE,
  martini               = TRUE,
  cdm_freiburg          = TRUE,
  cdm_munchen           = TRUE,
  cdm_florence          = TRUE,
  cdm_erspc_2023_06     = TRUE,
  cdm_dresden           = TRUE,
  cdm_diamond_2023_06   = TRUE,
  cdm_hongkong          = TRUE,
  cdm_malmo             = TRUE,
  cdm_mirror            = TRUE
)

# Competing-risk (death) cohort id for Aalen-Johansen:
deathCohortId <- 1802

# Step selectors: TRUE = run the step, FALSE = skip it
runCohorts          <- TRUE   # generate base cohorts
runDerivedCohorts   <- TRUE   # build index-year / age subcohorts
runCharacterizationBase    <- TRUE   # characterization of base cohorts + age-75+
runCharacterizationDerived <- TRUE   # characterization of derived subcohorts only
runConceptDiagnostics     <- TRUE   # separate concept-based diagnostics run (base only), merged into shiny zip
runIncidenceRates   <- TRUE   # IR: clinical outcomes
runIncidenceRatesTreatmentInitiation <- TRUE   # IR: treatment initiation
runTimeToEvent      <- TRUE   # KM: clinical outcomes
runTimeToEventTreatmentInitiation    <- TRUE   # KM: treatment initiation

# Age-group windows for IR/TTE stratification: [18-55), [55-75), [75-120), 120+
ageBreaks <- c(18, 55, 75, 120)

# ------------------------------------------------------------------------------
# 3. Execute the study (loop over all HZDR databases)
# ------------------------------------------------------------------------------
for (db in c("active_biotech", "martini", "cdm_freiburg", "cdm_munchen",
             "cdm_florence", "cdm_erspc_2023_06", "cdm_dresden",
             "cdm_diamond_2023_06", "cdm_hongkong", "cdm_malmo", "cdm_mirror")) {

  cdmDatabaseSchema        <- db                 # read-only CDM
  vocabularyDatabaseSchema <- cdmDatabaseSchema # usually same as CDM

  # Per-CDM selector lookup (defaults to FALSE if a CDM is missing from the vector):
  useWithoutPCa <- isTRUE(runWithoutPCa[[db]])

  # PLACEHOLDER: tag the results identifiers with the cohort-set selector so
  # "_withoutPCa" and untagged runs do not overwrite each other. Adjust the
  # naming convention to the site's results-schema layout as needed.
  tag <- if (useWithoutPCa) "_withoutPCa" else ""

  cohortDatabaseSchema <- paste0(db, "_analysis_results", tag)
  cohortTable          <- paste0("cohortRQ6", tag)
  databaseId           <- paste0(db, tag)        # no spaces
  outputFolder         <- file.path("~/work/output/RQ6SAT4Pioneer", databaseId)

  config <- UEHCoreAnalytics::createCoreConfig(
    connectionDetails        = connectionDetails,
    cdmDatabaseSchema        = cdmDatabaseSchema,
    vocabularyDatabaseSchema = vocabularyDatabaseSchema,
    cohortDatabaseSchema     = cohortDatabaseSchema,
    cohortTable              = cohortTable,
    databaseId               = databaseId,
    outputFolder             = outputFolder,
    minCellCount             = 5
  )

  execute(config, deathCohortId = deathCohortId, withoutPCa = useWithoutPCa,
          runCohorts = runCohorts, runDerivedCohorts = runDerivedCohorts,
          runCharacterizationBase = runCharacterizationBase,
          runCharacterizationDerived = runCharacterizationDerived,
          runConceptDiagnostics = runConceptDiagnostics,
          runIncidenceRates = runIncidenceRates,
          runIncidenceRatesTreatmentInitiation = runIncidenceRatesTreatmentInitiation,
          runTimeToEvent = runTimeToEvent,
          runTimeToEventTreatmentInitiation = runTimeToEventTreatmentInitiation,
          ageBreaks = ageBreaks)
}
