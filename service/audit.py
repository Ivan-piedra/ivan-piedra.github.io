"""From the notebook directory run python service/audit.py. Uses SQLite in memory."""
from pathlib import Path
import csv
import sqlite3

ROOT = Path(__file__).resolve().parents[1]
with (ROOT / "data/service_ratings.csv").open(newline="") as f:
    rows = [(r["form_id"], r["item"], int(r["stars"]) if r["stars"] else None)
            for r in csv.DictReader(f)]

# Key validation also catches an absent item row when its score would be blank.
forms = {f"S{i:03d}" for i in range(1, 113)}
items = {"Professionalism", "Attitude", "Initiative", "Task completion",
         "Privacy", "Punctuality", "Safety", "Issue reporting"}
expected = {(form, item) for form in forms for item in items}
checks, totals, summary, _ = (ROOT / "service-review.sql").read_text().split(";")

def audit(data):
    db = sqlite3.connect(":memory:")
    try:
        db.execute("CREATE TABLE ratings(form_id TEXT, item TEXT, stars INTEGER)")
        db.executemany("INSERT INTO ratings VALUES (?, ?, ?)", data)
        issues = db.execute(checks).fetchall()
        keys = set(db.execute("SELECT form_id, item FROM ratings"))
        if issues:
            raise ValueError("Check duplicate keys or invalid scores", issues)
        if keys != expected:
            raise ValueError("Check the form and item register", expected ^ keys)
        if db.execute(totals).fetchone() != (112, 8, 896):
            raise ValueError("Unexpected dimensions")
        return db.execute(summary).fetchall()
    finally:
        db.close()

if __name__ == "__main__":
    for row in audit(rows):
        print(*row, sep=" | ")
    # Mutations are temporary and never enter the reported totals.
    key = rows[0][:2]
    for name, altered in {
        "exact replay": rows + [rows[0]],
        "conflicting score": rows + [(*key, 1)],
        "missing item": rows[1:],
        "unknown form": [("S999", *rows[0][1:])] + rows[1:],
        "invalid score": [(*key, 6)] + rows[1:]
    }.items():
        try:
            audit(altered)
        except ValueError:
            print("Rejected", name)
        else:
            raise AssertionError(name)
