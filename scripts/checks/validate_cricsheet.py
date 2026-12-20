"""Compare retained matches and missing tosses with a full Cricsheet ZIP."""

import hashlib
import json
import subprocess
import sys
from collections import Counter
from pathlib import Path
from zipfile import ZipFile

ALIASES = {
    "Central Stags": "Central Districts",
    "Wellington Firebirds": "Wellington",
    "Auckland Aces": "Auckland",
    "Otago Volts": "Otago",
    "World-XI": "ICC World XI",
}


def team(name):
    name = name.removesuffix(" Women")
    return ALIASES.get(name, name)


def rows(name):
    # Use the recoded input so coverage refers to the paper's exact sample.
    path = f"data/derived/{name}.rds"
    code = f'jsonlite::stream_out(readRDS("{path}"), verbose=FALSE)'
    raw = subprocess.check_output(["Rscript", "-e", code], text=True)
    return [json.loads(line) for line in raw.splitlines()]


def compare(match, info):
    sides = {match[f"team{i}_id"]: team(match[f"team{i}"]) for i in (1, 2)}
    if set(sides.values()) != set(map(team, info["teams"])):
        return ["teams"]
    toss = info["toss"]
    outcome = info["outcome"]
    # Keep regulation ties separate from tiebreaker winners.
    recorded = sides.get(match["win_game"])
    if match["win_game"] == 0:
        draw = match["outcome"].startswith("Match drawn")
        recorded = "draw" if draw else "tie"
    checks = {
        "date": match["date"] == info["dates"][0],
        "toss": sides[match["win_toss"]] == team(toss["winner"]),
        "decision": ("bat" if match["bat"] else "field") == toss["decision"],
        "contested": not toss.get("uncontested", False),
        "result": recorded == team(outcome.get("winner") or outcome["result"]),
        "target": bool(match["duckworth_lewis"])
        == (outcome.get("method") in ("D/L", "DLS")),
    }
    return [key for key, ok in checks.items() if not ok]


def validate(path):
    matches = {str(row["id"]): row for row in rows("matches")}
    missing = {str(row["id"]): row for row in rows("toss_review")}
    pairs = {
        (m["date_raw"], frozenset(map(team, [m["team1"], m["team2"]])))
        for m in missing.values()
    }
    with path.open("rb") as source:
        print("SHA-256", hashlib.file_digest(source, "sha256").hexdigest())
    seen = set()
    coverage = Counter()
    discrepancies = Counter()
    candidates = []
    national = Counter()
    with ZipFile(path) as archive:
        for file in archive.namelist():
            if not file.endswith(".json"):
                continue
            key = Path(file).stem
            if key in seen:
                raise ValueError(f"Duplicate scorecard {key}")
            seen.add(key)
            info = json.loads(archive.read(file))["info"]
            pair = (info["dates"][0], frozenset(map(team, info["teams"])))
            if key in missing or pair in pairs:
                candidates.append((key, info["teams"], info["toss"]))
            if key not in matches:
                continue
            match = matches[key]
            coverage[match["format"]] += 1
            errors = compare(match, info)
            if errors:
                discrepancies.update(errors)
                print(
                    key,
                    errors,
                    info["dates"][0],
                    info["toss"],
                    info["outcome"],
                )
            if (
                not match["international_format"]
                and info["team_type"] == "international"
            ):
                national[match["format"]] += 1
    if not coverage:
        raise ValueError("No shared matches")
    total = sum(coverage.values())
    print("Archive", len(seen), "shared", total, dict(coverage))
    print("Discrepancies", dict(discrepancies))
    print("National sides outside Test/ODI/T20I labels", dict(national))
    print("Missing toss candidates", len(candidates), candidates)


if __name__ == "__main__":
    validate(Path(sys.argv[1]))
