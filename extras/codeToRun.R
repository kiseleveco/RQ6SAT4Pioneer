# Site-specific variables ONLY. Never commit credentials; source them from
# an untracked file (../credentials.r).

library(RQ6SAT4Pioneer)
source("../credentials.r")                       # site secrets, never committed

connectionDetails <- DatabaseConnector::createConnectionDetails(
  dbms = DBMS, user = USER, password = PASSWORD, server = SERVER, port = DB_PORT,
  pathToDriver = "/home/a_kiselev/Jdbc")

cdmDatabaseSchema        <- "marketscan_ccaemdcr_prod_merged"         # read-only CDM
vocabularyDatabaseSchema <- cdmDatabaseSchema                     # usually same as CDM
cohortDatabaseSchema     <- "marketscan_ccaemdcr_aug2025_results" # write-enabled; needs read/write/delete
cohortTable              <- "cohortRQ6"
cohortTableNew           <- "cohortTableNew"
targetTable              <- "targetTable"

databaseId          <- "MarketScan_combined_2026"           # short identifier, no spaces


config <- UEHCoreAnalytics::createCoreConfig(
  connectionDetails        = connectionDetails,
  cdmDatabaseSchema        = cdmDatabaseSchema,              # read-only CDM
  vocabularyDatabaseSchema = vocabularyDatabaseSchema,              # usually same as CDM
  cohortDatabaseSchema     = cohortDatabaseSchema,          # read/write/delete
  cohortTable              = cohortTable,
  databaseId               = "MarketScan",              # no spaces
  outputFolder             = "/home/a_kiselev/output/RQ6SAT4Pioneer",
  minCellCount             = 5
)


# Selector: which cohort set to run.
#   TRUE  -> "_withoutPCa" files (CohortsToCreate_withoutPCa.csv,
#            DerivedCohorts_withoutPCa.csv)
#   FALSE -> untagged files (CohortsToCreate.csv, DerivedCohorts.csv)
runWithoutPCa <- FALSE

# Step selectors: TRUE = run the step, FALSE = skip it
runCohorts          <- TRUE   # generate base cohorts
runDerivedCohorts   <- TRUE   # build index-year / age subcohorts
runCharacterizationBase    <- TRUE   # characterization of base cohorts + age-75+
runCharacterizationDerived <- TRUE   # characterization of derived subcohorts only
runConceptDiagnostics     <- TRUE   # separate concept-based diagnostics run (base only), merged into shiny zip
runIncidenceRates   <- TRUE   # IR: clinical outcomes
runIncidenceRatesTreatmentInitiation <- TRUE   # IR: treatment initiation (1926 -> treatments)
runTimeToEvent      <- TRUE   # KM: clinical outcomes
runTimeToEventTreatmentInitiation    <- TRUE   # KM: treatment initiation

# Age-group windows for IR/TTE stratification: [18-55), [55-75), [75-120), 120+
ageBreaks <- c(18, 55, 75, 120)

execute(config, deathCohortId = deathCohortId, withoutPCa = runWithoutPCa, incremental = FALSE,
        runCohorts = runCohorts, runDerivedCohorts = runDerivedCohorts,
        runCharacterizationBase = runCharacterizationBase,
        runCharacterizationDerived = runCharacterizationDerived,
        runConceptDiagnostics = runConceptDiagnostics,
        runIncidenceRates = runIncidenceRates,
        runIncidenceRatesTreatmentInitiation = runIncidenceRatesTreatmentInitiation,
        runTimeToEvent = runTimeToEvent,
        runTimeToEventTreatmentInitiation = runTimeToEventTreatmentInitiation,
        ageBreaks = ageBreaks)
