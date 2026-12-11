# Service Quality & Satisfaction Analysis

[Open the notebook](Service%20Quality%20and%20Satisfaction%20Analysis.ipynb)

**Internship Project** · Reconstructed with Synthetic Data

During my summer internship at New Hang Social Work Service Center in Beijing, I reviewed feedback in Excel and proposed a five-star scale across eight service dimensions to my supervisor. The team incorporated parts of that proposal into its review. After returning to the U.S., I supported the center remotely and volunteered on later visits to Beijing. For this portfolio, I built a workbook and added SQL checks and an R analysis to see how unanswered questions affect the reported score.

This exercise uses 112 simulated forms with eight items each. One row represents a form and an item, even if the respondent skipped that item. The program expects forms S001 through S112 and the eight labels in audit.py.

- Open Service-Ratings.xlsx and change Summary B8. Item coverage is the number of valid answers divided by returned forms. The positive share uses valid answers only.
- In the notebook directory run `python audit.py`. The checks use Python's standard library and SQLite. The five deliberately damaged test inputs exist only in memory. Conflicting scores require source review.
- Run the R notebook from the same directory to reproduce the table and the chart. The Excel and CSV copies use identical starting ratings. Changes in Excel stay in that workbook.

Only item-level summaries are meaningful for these generated forms.
