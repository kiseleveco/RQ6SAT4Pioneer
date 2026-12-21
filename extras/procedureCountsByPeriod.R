#!/usr/bin/env Rscript
# ==============================================================================
# procedureCountsByPeriod.R
#
# Interrogates the OMOP CDM procedure_occurrence table and outputs, per
# procedure concept, the difference between the 2011-2015 and 2016-2024
# occurrence counts. Sorted by the difference descending: procedures with
# larger counts in 2011-2015 than in 2016-2024 appear on top.
#
# Usage:
#   Rscript extras/procedureCountsByPeriod.R [cdmDatabaseSchema] [outputCsv]
# Connection comes from DB_* environment variables or ../credentials.r
# (same pattern as codeToRunHZDR.R).
# ==============================================================================

args <- commandArgs(trailingOnly = TRUE)
cdmDatabaseSchema <- if (length(args) >= 1) args[1] else Sys.getenv("CDM_SCHEMA", "cdm")
outputCsv         <- if (length(args) >= 2) args[2] else "procedure_counts_2011_2015_vs_2016_2024.csv"

# --- connection -------------------------------------------------------------
if (file.exists("../credentials.r")) source("../credentials.r")
connectionDetails <- DatabaseConnector::createConnectionDetails(
  dbms = Sys.getenv("DBMS"),
  user = Sys.getenv("DB_USER", unset = db_user),
  password = Sys.getenv("DB_PASSWORD", unset = db_pass),
  server = Sys.getenv("DB_SERVER"),
  port = Sys.getenv("DB_PORT"),
  pathToDriver = Sys.getenv("DATABASECONNECTOR_JAR_FOLDER")
)

# --- SQL --------------------------------------------------------------------
sql <- "
SELECT
  p.procedure_concept_id,
  c.concept_name,
  c.vocabulary_id,
  SUM(CASE WHEN EXTRACT(YEAR FROM p.procedure_date) BETWEEN 2011 AND 2015
           THEN 1 ELSE 0 END) AS count_2011_2015,
  SUM(CASE WHEN EXTRACT(YEAR FROM p.procedure_date) BETWEEN 2016 AND 2024
           THEN 1 ELSE 0 END) AS count_2016_2024,
  SUM(CASE WHEN EXTRACT(YEAR FROM p.procedure_date) BETWEEN 2011 AND 2015
           THEN 1 ELSE 0 END)
  - SUM(CASE WHEN EXTRACT(YEAR FROM p.procedure_date) BETWEEN 2016 AND 2024
             THEN 1 ELSE 0 END) AS diff_2011_2015_minus_2016_2024
FROM @cdm_schema.procedure_occurrence p
LEFT JOIN @cdm_schema.concept c
  ON c.concept_id = p.procedure_concept_id
WHERE EXTRACT(YEAR FROM p.procedure_date) BETWEEN 2011 AND 2024
GROUP BY p.procedure_concept_id, c.concept_name, c.vocabulary_id
ORDER BY diff_2011_2015_minus_2016_2024 DESC, count_2011_2015 DESC
"

rendered <- SqlRender::render(sql, cdm_schema = cdmDatabaseSchema)

message("CDM schema: ", cdmDatabaseSchema)
res <- DatabaseConnector::querySql(connectionDetails, rendered)
message("Rows returned: ", nrow(res))
print(head(res, 50))

write.csv(res, outputCsv, row.names = FALSE)
message("Written to: ", normalizePath(outputCsv))
