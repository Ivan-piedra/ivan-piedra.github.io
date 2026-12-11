# ICU Data Integration

[Open the notebook](ICU%20Data%20Integration.ipynb)

Team coursework · UCLA Biostatistics 203B

The notebook and cohort-check.sql use three synthetic stays. Run the SQL in a new SQLite 3.25+ database. The example checks the latest available lab at entry and the first in-stay vital sign. It also keeps a stay with no eligible lab.

## From the original project

- `cohort.R` adapts the dbplyr pipeline across five BigQuery tables, derives nine labs and five vital signs, standardizes categories, checks the final key and prepares the cohort.
- `app.R` implements the two Shiny tabs for cohort exploration and individual timelines. The timeline uses additional source tables. The original default record identifier and connection settings were removed.
- `connect.R` uses your own authorized BigQuery configuration. These sources require a compatible MIMIC-IV 3.1 schema with the course tables in one dataset, your own project and a billing account. Do not use on a public Shiny server.

For an authorized local run, use R with tidyverse, lubridate, DBI, dbplyr, bigrquery, readr and shiny. Configure BigQuery authorization separately, set MIMIC_PROJECT, MIMIC_DATASET, BQ_BILLING_PROJECT and ICU_PRIVATE_DIR (an existing private folder). From this directory run `Rscript cohort.R` and then `shiny::runApp(".")` in R. Running the source can incur BigQuery charges. The offline example never connects.

The original lab rule keeps a single record if store times tie. A deployment would need a stable secondary key for discrepant labs at the same timestamp. For vitals the source averages tied first measurements.
