"""Extract the toss fields for the County Championship rule period."""

import csv
import json
import sys
from pathlib import Path
from zipfile import ZipFile

with ZipFile(sys.argv[1]) as archive:
    rows = []
    for path in sorted(archive.namelist()):
        if not path.endswith(".json"):
            continue
        info = json.loads(archive.read(path))["info"]
        date = info["dates"][0]
        if not "2016" <= date < "2020":
            continue
        toss = info["toss"]
        if toss["winner"] not in info["teams"] or toss["decision"] not in (
            "bat",
            "field",
        ):
            raise ValueError(path)
        rows.append(
            (
                Path(path).stem,
                date,
                *sorted(info["teams"]),
                toss["winner"],
                toss["decision"],
                int(toss.get("uncontested", False)),
            )
        )

if not rows:
    raise ValueError("No matches in rule period")
target = Path("data/raw/county_tosses.csv")
with target.open("w", newline="", encoding="utf8") as out:
    writer = csv.writer(out, lineterminator="\n")
    header = ["id", "date", "a", "b", "winner", "choice", "uncontested"]
    writer.writerow(header)
    writer.writerows(rows)
