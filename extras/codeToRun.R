# Site-specific variables ONLY. Never commit credentials; source them from
# an untracked file (../credentials.r).

library(RQ6SAT4Pioneer)
source("../credentials.r")                       # site secrets, never committed

connectionDetails <- DatabaseConnector::createConnectionDetails(
  dbms = DBMS, user = USER, password = PASSWORD, server = SERVER, port = DB_PORT,
  pathToDriver = "/home/a_kiselev/Jdbc")

config <- UEHCoreAnalytics::createCoreConfig(
  connectionDetails        = connectionDetails,
  cdmDatabaseSchema        = "cdm_schema",              # read-only CDM
  vocabularyDatabaseSchema = "cdm_schema",              # usually same as CDM
  cohortDatabaseSchema     = "results_schema",          # read/write/delete
  cohortTable              = "cohort_study",
  databaseId               = "MarketScan",              # no spaces
  outputFolder             = "/home/a_kiselev/output/RQ6SAT4Pioneer",
  minCellCount             = 5
)

# Database/study-specific parameters that are NOT in CSVs go here, e.g. the
# competing-risk (death) cohort id for Aalen-Johansen:
deathCohortId <- 1802

# Selector: which cohort set to run.
#   TRUE  -> "_withoutPCa" files (CohortsToCreate_withoutPCa.csv,
#            DerivedCohorts_withoutPCa.csv)
#   FALSE -> untagged files (CohortsToCreate.csv, DerivedCohorts.csv)
runWithoutPCa <- TRUE

execute(config, deathCohortId = deathCohortId, withoutPCa = runWithoutPCa)
