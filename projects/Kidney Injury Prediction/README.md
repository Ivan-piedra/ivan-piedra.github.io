# Early Kidney Injury Prediction

[Open the notebook](Early%20Kidney%20Injury%20Prediction.ipynb)

Team coursework · UCLA Biostatistics 203B / 212A

I worked on the observation window and feature definitions. The report’s aggregate scores in data/aki_metrics.csv are the reference for the notebook. The notebook runs with base R without clinical records.

**Code edition** · workflow.R adapts the local project analysis to read from a configurable folder. Its recipe follows the submitted report’s order of median imputation before the correlation filter. The code builds the cohort, defines the operational outcome, derives first-day variables, excludes label sources, tunes two tree models and evaluates all three models. Split and tuning seeds follow the course workflow. The source is provided for inspection. Exact agreement with the original fit has not been tested on a new clinical extract.

**Authorized reproduction** · For a private MIMIC-IV environment, set MIMIC_ROOT to a compatible release containing the hosp and icu folders. AKI_PRIVATE_DIR must be an empty private working directory with room for two large Parquet datasets, the cohort and predictions. Use R, tidyverse, lubridate, arrow, tidymodels, yardstick, ranger and xgboost. Run `Rscript workflow.R` in this directory. Never distribute the generated files. The course project selects first stays lasting at least 72 hours. This retrospective restriction uses future information and limits generalization at hour 24.

**App** · The Shiny source reads the local results. Use `shiny::runApp(".")` with shiny, DT, plotly and scales in an authorized environment. Optional trajectory, importance and calibration panels require their separate original objects. No patient files, connection information or model objects are in the download.
