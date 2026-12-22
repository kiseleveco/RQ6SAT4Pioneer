cdmDatabaseSchema <- "marketscan_ccaemdcr_aug2025"
outputCsv         <- "/home/a_kiselev/output/RQ6SAT4Pioneer/procedure_counts_2011_2015_vs_2016_2024_aug2025.csv"

# --- connection -------------------------------------------------------------
if (file.exists("../credentials.r")) source("../credentials.r")
connectionDetails <- DatabaseConnector::createConnectionDetails(
  dbms = DBMS, user = USER, password = PASSWORD, server = SERVER, port = DB_PORT,
  pathToDriver = "/home/a_kiselev/Jdbc")
conn <- DatabaseConnector::connect(connectionDetails)

# --- SQL --------------------------------------------------------------------
sql <- "
SELECT
  p.procedure_concept_id, p.procedure_source_value, p.procedure_source_concept_id,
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
GROUP BY p.procedure_concept_id, c.concept_name, c.vocabulary_id, p.procedure_source_value, p.procedure_source_concept_id
ORDER BY diff_2011_2015_minus_2016_2024 DESC, count_2011_2015 DESC
"

rendered <- SqlRender::render(sql, cdm_schema = cdmDatabaseSchema)

message("CDM schema: ", cdmDatabaseSchema)
res <- DatabaseConnector::querySql(conn, rendered)
message("Rows returned: ", nrow(res))
print(head(res, 50))

write.csv(res, outputCsv, row.names = FALSE)
message("Written to: ", normalizePath(outputCsv))
