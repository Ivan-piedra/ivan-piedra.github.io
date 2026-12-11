# Shiyu Guo

**Data Science & Analytics** · Los Angeles, CA · [Email](mailto:guoshiyu.jocelyn@gmail.com)

I’m a UCLA graduate student with a background in economics. I’m looking for data science and analytics roles where I can help teams understand their customers and improve how they operate.

[View portfolio](https://syguo7.github.io/) · [Resume PDF](https://syguo7.github.io/Shiyu-Guo-Resume.pdf) · [Portfolio PDF](https://syguo7.github.io/Shiyu-Guo-Portfolio.pdf)

## Selected projects

Open a project title to read its notebook with the saved results. The files link brings together its code, inputs and project notes.

| Project notebook | Tools | Project context | Project files |
| --- | --- | --- | --- |
| [Service Quality & Satisfaction Analysis](projects/Service%20Quality/Service%20Quality%20and%20Satisfaction%20Analysis.ipynb) | Excel, SQL, R | Internship project · Reconstructed with synthetic data | [Files](projects/Service%20Quality) |
| [Video Performance Analysis](projects/Video%20Performance/Video%20Performance%20Analysis.ipynb) | Python, pandas | Independent project · Personal Bilibili data | [Files](projects/Video%20Performance) |
| [E-commerce Reconciliation](projects/E-commerce%20Reconciliation/E-commerce%20Reconciliation.ipynb) | SQL, SQLite | Internship project · Reconstructed with synthetic data | [Files](projects/E-commerce%20Reconciliation) |
| [Clinical Trial Model Comparison](projects/Clinical%20Trial%20Models/Clinical%20Trial%20Model%20Comparison.ipynb) | Python, scikit-learn, XGBoost | UCLA 212B · Team coursework | [Files](projects/Clinical%20Trial%20Models) |
| [BMI and Insulin Resistance](projects/Insulin%20Resistance/BMI%20and%20Insulin%20Resistance.ipynb) | R, nlme | UCLA M236 · Individual coursework | [Files](projects/Insulin%20Resistance) |
| [ICU Data Integration](projects/ICU%20Data%20Integration/ICU%20Data%20Integration.ipynb) | R, SQL, BigQuery, Shiny | UCLA 203B · Team coursework | [Files](projects/ICU%20Data%20Integration) |
| [Early Kidney Injury Prediction](projects/Kidney%20Injury%20Prediction/Early%20Kidney%20Injury%20Prediction.ipynb) | R, tidymodels | UCLA 203B / 212A · Team coursework | [Files](projects/Kidney%20Injury%20Prediction) |

<details>
<summary>Running the notebooks</summary>

Open Jupyter in the folder for the project you want to run. All seven notebooks work offline once their dependencies are installed.

- The Python notebooks use Python 3.10+, pandas, scikit-learn 1.2–1.7, Matplotlib 3.6+ and SQLite 3.25+. The clinical trial project lists separate dependencies for training the models.
- The service quality, BMI, ICU and kidney injury notebooks run with R 4.2+ and IRkernel. Their project guides cover the original research workflows and any additional data access they require.
- The service quality project includes an Excel workbook with an item selector in Summary B8 (requires XLOOKUP). Open its project guide to run the SQLite validation.
- The e-commerce and ICU folders each include a standalone SQL example. Run each in a fresh SQLite database.

</details>

## Sources

- Personal Bilibili exports, shared as masked time series on a common index within each metric.
- [ACTG 175](https://archive.ics.uci.edu/dataset/890/aids%2Bclinical%2Btrials%2Bgroup%2Bstudy%2B175), UCI Machine Learning Repository. The notebook reads saved test counts. The optional script fits the models from the study data.
- Study of Women’s Health Across the Nation, [ICPSR](https://www.icpsr.umich.edu/web/NACDA/studies/28762). Only aggregate output accompanies the analysis code.
- [MIMIC-IV](https://physionet.org/content/mimiciv/3.1/), PhysioNet. The offline notebooks use synthetic events or aggregate team results. Database workflows require separate authorization.

UCLA · Master of Data Science in Health (MDSH) · Expected June 2027  
University of Washington · B.A. in Economics · 2025
