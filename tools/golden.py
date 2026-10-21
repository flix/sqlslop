#!/usr/bin/env python3
"""Run tools/golden_queries.txt against the Chinook database with Python's
sqlite3 and write test/golden/chinook.json.

Each entry: {"sql": ..., "columns": [...], "rows": [[v, ...], ...]} where a
value is null, an integer, a string, {"real": "<repr>"} or {"blob": "<hex>"}.
Reals are encoded as their repr so that the Flix side can parse them back
bit-exactly with Float64.fromString.

Run from the repository root:  python3 tools/golden.py
"""
import json
import os
import sqlite3
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DB = os.path.join(ROOT, "test", "fixtures", "Chinook_Sqlite.sqlite")
QUERIES = os.path.join(ROOT, "tools", "golden_queries.txt")
OUT = os.path.join(ROOT, "test", "golden", "chinook.json")


def encode(v):
    if v is None or isinstance(v, (int, str)):
        return v
    if isinstance(v, float):
        return {"real": repr(v)}
    if isinstance(v, bytes):
        return {"blob": v.hex()}
    raise TypeError(type(v))


def main():
    con = sqlite3.connect(DB)
    entries = []
    with open(QUERIES) as f:
        for line in f:
            sql = line.strip()
            if not sql or sql.startswith("#"):
                continue
            cur = con.execute(sql)
            columns = [d[0] for d in cur.description]
            rows = [[encode(v) for v in row] for row in cur.fetchall()]
            entries.append({"sql": sql, "columns": columns, "rows": rows})
    os.makedirs(os.path.dirname(OUT), exist_ok=True)
    with open(OUT, "w") as f:
        json.dump(entries, f, indent=1, ensure_ascii=False)
        f.write("\n")
    print(f"{len(entries)} queries, sqlite {sqlite3.sqlite_version} -> {os.path.relpath(OUT, ROOT)}")


if __name__ == "__main__":
    sys.exit(main())
