# Video Performance Analysis

[Open the notebook](Video%20Performance%20Analysis.ipynb)

Independent analysis of my own Bilibili videos. Open the notebook in this folder. It needs Python 3.10+, pandas and Matplotlib.

- Each row in data/hourly.csv represents one reporting hour. The data/daily.csv file uses the first seven reporting dates available. V11 stops at hour 41 and day 2. Keep it for the completeness audit.
- The indices preserve comparisons across posts. Each view increment is divided by the largest first-week view total in the sample and multiplied by 100. Follows use their own denominator. The scale is constant across posts and periods, so the weekly normalization has no effect on the early ordering. I verified all four orders against the original counts after rounding. It is a display transformation, unsuitable for estimating conversion rates.
- For 13 of the 18 pairs the daily feed starts one calendar date before the first hourly timestamp. The two clocks serve different purposes. Early checks count reporting hours and week one counts reporting dates. Hourly follow counts are unavailable.
- For the original preparation step, `python prepare.py private_pairs new_folder` takes one pair of locally renamed exports per ID. Each CSV has a header, a totals row and period increments in time order. Use the names V01-hourly.csv and V01-daily.csv, etc. The script checks full-period totals before trimming. Only the indexed tables are shared.
