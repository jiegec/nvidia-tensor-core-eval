#!/usr/bin/env python3
"""Map each generated DotUnit to Nangate45 with Yosys and collect cell area.

The Nangate45 liberty is not vendored. Download it from OpenROAD-flow-scripts:

  flow/platforms/nangate45/lib/NangateOpenCellLibrary_typical.lib

and either place it at `.cache/nangate45/` or set `NANGATE45=/path/to/lib`.
"""
import argparse
import csv
import os
import re
import subprocess
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DEFAULT_LIB = os.path.join(ROOT, ".cache", "nangate45", "NangateOpenCellLibrary_typical.lib")
DEFAULT_SV = os.path.join(ROOT, "generated", "sv")
DEFAULT_OUT = os.path.join(ROOT, "out", "yosys")


def parse(text):
    area = re.search(r"Chip area for module '\\DotUnit':\s*([0-9.]+)", text)
    cells = re.search(r"^\s*(\d+)\s+[0-9.E+]+\s+cells\s*$", text, re.M)
    return (
        float(area.group(1)) if area else None,
        int(cells.group(1)) if cells else None,
    )


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--lib", default=os.environ.get("NANGATE45", DEFAULT_LIB))
    ap.add_argument("--sv", default=DEFAULT_SV)
    ap.add_argument("--out", default=DEFAULT_OUT)
    ap.add_argument("--only", default="", help="comma-separated preset names")
    args = ap.parse_args()

    os.makedirs(args.out, exist_ok=True)
    abc_script = os.path.join(args.out, "abc.script")
    with open(abc_script, "w") as f:
        # Lighter than Yosys' full default ABC flow; area is within ~10% while
        # the run time is practical for the large dot units.
        f.write("strash\n&get -n\n&dch -f\n&nf\n&put\n")
    names = sorted(
        d for d in os.listdir(args.sv)
        if os.path.isdir(os.path.join(args.sv, d))
    )
    if args.only:
        wanted = set(args.only.split(","))
        names = [n for n in names if n in wanted]

    rows = []
    for name in names:
        sv = os.path.join(args.sv, name, "DotUnit.sv")
        log = os.path.join(args.out, name + ".log")
        script = "; ".join([
            f"read_verilog -sv {sv}",
            "hierarchy -top DotUnit",
            "proc", "opt", "memory", "opt", "techmap", "opt",
            f"abc -liberty {args.lib} -script {abc_script}",
            "opt",
            f"stat -liberty {args.lib}",
        ])
        proc = subprocess.run(["yosys", "-p", script], capture_output=True, text=True)
        text = proc.stdout + proc.stderr
        open(log, "w").write(text)
        area, cells = parse(text)
        rows.append((name, area, cells, proc.returncode))
        print(f"{name}: area={area} cells={cells} rc={proc.returncode}")

    csv_path = os.path.join(args.out, "results.csv")
    with open(csv_path, "w", newline="") as f:
        w = csv.writer(f, lineterminator="\n")
        w.writerow(["name", "area_um2", "cells", "rc"])
        w.writerows(rows)
    print(f"wrote {csv_path}")
    return 0 if all(r[3] == 0 for r in rows) else 1


if __name__ == "__main__":
    sys.exit(main())
