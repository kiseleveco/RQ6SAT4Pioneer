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

execute(config, deathCohortId = deathCohortId, withoutPCa = runWithoutPCa, incremental = FALSE)
