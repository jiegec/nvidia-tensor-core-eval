#!/usr/bin/env python3
"""Rebuild synth/results.csv from the report directories."""
import csv, glob, os, re

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
UTIL_RE = {
    "lut": r"\|\s+Slice LUTs\*?\s+\|\s+(\d+)",
    "lut_logic": r"\|\s+LUT as Logic\s+\|\s+(\d+)",
    "ff": r"\|\s+Slice Registers\s+\|\s+(\d+)",
    "dsp": r"\|\s+DSPs\s+\|\s+(\d+)",
}

def parse(d):
    res = {k: "" for k in ["lut", "lut_logic", "ff", "dsp", "datapath_ns", "logic_levels"]}
    up = os.path.join(d, "util.rpt")
    if os.path.exists(up):
        t = open(up).read()
        for k, r in UTIL_RE.items():
            m = re.search(r, t)
            res[k] = m.group(1) if m else ""
    sp = os.path.join(d, "summary.txt")
    if os.path.exists(sp):
        for line in open(sp):
            p = line.split()
            if len(p) == 2 and p[0] in res:
                res[p[0]] = p[1]
    return res

rows = []
for d in sorted(glob.glob(os.path.join(ROOT, "synth", "*"))):
    if not os.path.isdir(d) or not os.path.exists(os.path.join(d, "summary.txt")):
        continue
    rows.append(dict(name=os.path.basename(d), **parse(d), error=""))
out = os.path.join(ROOT, "synth", "results.csv")
with open(out, "w", newline="") as f:
    w = csv.DictWriter(f, fieldnames=["name", "lut", "lut_logic", "ff", "dsp",
                                      "datapath_ns", "logic_levels", "error"])
    w.writeheader()
    w.writerows(rows)
print(f"synth/results.csv: {len(rows)} rows")
