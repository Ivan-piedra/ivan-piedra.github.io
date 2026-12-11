# Clinical Trial Model Comparison

[Open the notebook](Clinical%20Trial%20Model%20Comparison.ipynb)

Team coursework · UCLA Biostatistics 212B. I led the Python implementation and comparison. The notebook builds a new review-capacity analysis from the three original test confusion matrices in results.csv.

## Training code

I adapted the data preparation, feature specification, cross-validation grids and evaluation from the course notebook into train.py. The optional refit needs a separate Python environment. From the notebook directory run `python -m pip install -r requirements.txt` and then one of these commands.

- `python train.py --selected` refits the previously selected settings. This is a shorter run.
- `python train.py` repeats all five-fold searches. The largest grid has 324 candidates.
- Append `--csv /path/to/actg.csv` to supply a local copy with the original columns, including trt and cid. Otherwise the script queries [UCI dataset 890](https://archive.ics.uci.edu/dataset/890/aids%2Bclinical%2Btrials%2Bgroup%2Bstudy%2B175).

Keep the original row order for the seeded split. The script prints a new table and leaves results.csv intact. A refit can vary with package versions and data order. The saved values are from the team run. They do not include a threshold chosen after inspecting the test set. Each count is for the default classification rule. This is classification of the recorded label with censoring, not survival estimation.
