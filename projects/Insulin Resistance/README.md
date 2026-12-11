# BMI and Insulin Resistance

[Open the notebook](BMI%20and%20Insulin%20Resistance.ipynb)

Individual coursework · UCLA Biostatistics M236 · Shiyu Guo

The companion notebook uses saved coefficients, their covariance and contrasts. This folder includes the analysis code extracted from my final R Markdown report. It builds the cohort, checks trajectories, fits alternative mean and covariance structures, refines the time curve, refits by REML, computes contrasts and checks the result with an independent cohort reconstruction and a second optimizer.

## Two levels of reproduction

- Open the notebook in this folder for an offline analysis with base R. The CSV files in results/ are aggregate checks from the refit. The model comparison shows why I kept a simpler correlation structure among the sensitivity fits.
- For the source analysis use R 4.5, nlme, ggplot2 and your own authorized ICPSR releases. Set `SWAN_ROOT` to the folder containing `data/raw` and `data/extracted`. Retain the ICPSR_<study>-*.zip archives in raw. Each corresponding ICPSR_<study> subdirectory of extracted must contain one R data file ending in .rda. The baseline [SWAN release](https://www.icpsr.umich.edu/web/NACDA/studies/28762) and visits 1, 3, 4, 5, 6, 7 use studies 28762, 29221, 29701, 30142, 30501, 31181, 31901 respectively.
- Run `Rscript --vanilla longitudinal.R` in this folder. Write new output to a private directory with `SWAN_OUTPUT_DIR` or use the default local-results folder inside SWAN_ROOT. Keep all generated outputs local. No records or fitted model objects are included.

The portfolio script replaces the report’s machine-specific settings and table formatting, skips serialized observations and model objects, and keeps the statistical steps. Five exported comparison and check files matched the original analysis when rerun locally.
