# Shiyu Guo

**Data Science & Analytics** · Los Angeles, CA · [Email](mailto:guoshiyu.jocelyn@gmail.com)

I’m a UCLA graduate student with a background in economics. I’m looking for data science and analytics roles where I can help teams understand their customers and improve how they operate.

[View portfolio](https://syguo7.github.io/) · [Download the portfolio PDF](Shiyu-Guo-Portfolio.pdf)

## Selected projects

| Notebook | Tools | My work | Code and inputs |
| --- | --- | --- | --- |
| [Service Quality & Satisfaction Analysis](02-feedback-quality.ipynb) | Excel, SQL, R | Internship Project · Reconstructed with Synthetic Data<br>I proposed an eight-dimension rating scale. For this version I analyzed the impact of skipped items. | [Excel workbook](Service-Ratings.xlsx) · [Validation](service/README.md) |
| [Clinical Trial Model Comparison](03-model-evaluation.ipynb) | Python, scikit-learn, XGBoost | UCLA 212B team coursework. I led the Python model comparison and revisited the review budget. | [Training grids and saved test results](actg/README.md) |
| [E-commerce Reconciliation](04-ecommerce-reconciliation.ipynb) | SQL, SQLite | Internship Project · Reconstructed with Synthetic Data<br>I reconciled sales in MySQL. For this version I tested whether a partial rerun missed late postings. | [SQL, reports and 12 tests](reconciliation/README.md) |
| [BMI and Insulin Resistance](05-swan-trajectories.ipynb) | R, nlme | UCLA M236 individual coursework. I fitted a longitudinal model and checked the association under alternative assumptions. | [SWAN analysis and validation](swan/README.md) |
| [Video Performance Analysis](01-video-growth.ipynb) | Python, pandas | Independent. I ranked my own posts and checked whether one breakout changed the result. | [Masked indices and export preparation](video/README.md) |
| [ICU Data Integration](06-icu-data-integration.ipynb) | R, SQL, BigQuery, Shiny | UCLA 203B team coursework. Our team built a stay-level dataset and an interactive Shiny app. | [BigQuery and Shiny code](icu/README.md) · [SQLite example](cohort-check.sql) |
| [Early Kidney Injury Prediction](07-aki-prediction.ipynb) | R, tidymodels | UCLA 203B / 212A team coursework. I contributed to the observation window and feature definitions. | [Study workflow and Shiny source](aki/README.md) |

## Running the notebooks

Open any notebook to read its code, plot and saved output. To rerun it, start Jupyter in this folder and keep the subfolders in place. All seven notebooks run offline once their packages are installed.

- **Python** · Python 3.10+, pandas, scikit-learn 1.2–1.7, Matplotlib 3.6+ and SQLite 3.25+. The optional ACTG training run has [separate requirements](actg/requirements.txt).
- **R** · R 4.2+ and IRkernel for the service, SWAN, ICU and kidney injury notebooks. The notebooks use base R. The full research workflows have additional dependencies and input requirements in their guides.
- **SQL** · Run [the reconciliation example](reconciliation/demo.sql) and [the ICU join check](cohort-check.sql) in separate fresh SQLite databases. To import and test the service ratings, run `python service/audit.py` from this directory.
- **Excel** · Use the selector in Summary B8 in a version with XLOOKUP. The workbook and CSV store separate copies of the starting ratings.

## Sources

- Personal Bilibili exports, shared as masked time series on a common index within each metric.
- [ACTG 175](https://archive.ics.uci.edu/dataset/890/aids%2Bclinical%2Btrials%2Bgroup%2Bstudy%2B175), UCI Machine Learning Repository. The notebook reads saved test counts. The optional script fits the models from the study data.
- Study of Women’s Health Across the Nation, [ICPSR](https://www.icpsr.umich.edu/web/NACDA/studies/28762). Only aggregate output accompanies the analysis code.
- [MIMIC-IV](https://physionet.org/content/mimiciv/3.1/), PhysioNet. The offline notebooks use synthetic events or aggregate team results. Database workflows require separate authorization.

UCLA · Master of Data Science in Health (MDSH) · Expected June 2027  
University of Washington · B.A. in Economics · 2025
