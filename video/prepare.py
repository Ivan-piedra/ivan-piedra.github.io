"""Rebuild indices from local CSV pairs. No account access or network required.
Use a private folder with one pair per post. Only relative periods are exported.
Pass one directory containing V01-hourly.csv, V01-daily.csv, and so on, with
a header, totals row and contiguous observations. Write to a fresh directory.
"""
from datetime import datetime, timedelta
from pathlib import Path
import csv
import re
import sys

def read(path, unit):
    with path.open(encoding="utf-8-sig", newline="") as file:
        header, totals, *records = csv.reader(file)
    if header[:3] != ["时间", "播放量", "涨粉"]:
        raise ValueError(f"Unexpected column order in {path.name}")
    fmt = "%Y/%m/%d %H:%M" if unit == "hour" else "%Y/%m/%d"
    step = timedelta(hours=1) if unit == "hour" else timedelta(days=1)
    dates = [datetime.strptime(r[0], fmt) for r in records]
    if not dates or any(b-a != step for a, b in zip(dates, dates[1:])):
        raise ValueError(f"Invalid timeline in {path.name}")
    for c in ((1, 2) if unit == "day" else (1,)):
        vals = [int(r[c]) for r in records]
        if min(vals) < 0 or sum(vals) != int(totals[c]):
            raise ValueError(f"Check source totals in {path.name}")
    return [(int(r[1]), int(r[2]) if unit == "day" else None) for r in records[:48 if unit=="hour" else 7]]

def prepare(folder, dest):
    keys = lambda suffix: {p.name.split("-")[0] for p in folder.glob("*-"+suffix+".csv")}
    vids = sorted(keys("hourly"))
    if not vids or set(vids) != keys("daily") or any(not re.fullmatch(r"V[0-9]+", v) for v in vids):
        raise ValueError("Pair each masked ID across both exports")
    streams = {kind: {v: read(folder / f"{v}-{kind}.csv", unit) for v in vids}
               for kind, unit in [("hourly","hour"), ("daily","day")]}
    scales = [max(sum(r[c] for r in daily) for daily in streams["daily"].values())
              for c in (0, 1)]
    if min(scales) <= 0:
        raise ValueError("Both metrics need positive totals")
    dest.mkdir(exist_ok=False)
    for kind, series in streams.items():
        day = kind == "daily"
        with (dest / f"{kind}.csv").open("w", newline="") as file:
            w = csv.writer(file, lineterminator="\n")
            w.writerow(["video", "day" if day else "hour", "view_index"] +
                       (["follow_index"] if day else []))
            for key, obs in series.items():
                for t, pair in enumerate(obs, 1):
                    w.writerow([key,t]+[round(100*pair[c]/scales[c],5)
                                        for c in range(2 if day else 1)])

if __name__ == "__main__":
    if len(sys.argv) != 3:
        raise SystemExit("python prepare.py <paired_exports> <new_folder>")
    prepare(Path(sys.argv[1]), Path(sys.argv[2]))
