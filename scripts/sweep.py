#!/usr/bin/env python3
"""Run Vivado synthesis for every generated combinational DotUnit."""
import argparse
import csv
import glob
import os
import re
import subprocess
from concurrent.futures import ThreadPoolExecutor, as_completed

VIVADO = os.environ.get("VIVADO", "vivado")
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

UTIL_RE = {
    "lut": r"\|\s+Slice LUTs\*?\s+\|\s+(\d+)",
    "ff": r"\|\s+Slice Registers\s+\|\s+(\d+)",
    "dsp": r"\|\s+DSPs\s+\|\s+(\d+)",
    "lut_logic": r"\|\s+LUT as Logic\s+\|\s+(\d+)",
}


def parse(outdir):
    res = {"lut": "", "ff": "", "dsp": "", "lut_logic": "",
           "datapath_ns": "", "logic_levels": ""}
    up = os.path.join(outdir, "util.rpt")
    if os.path.exists(up):
        t = open(up).read()
        for k, r in UTIL_RE.items():
            m = re.search(r, t)
            res[k] = m.group(1) if m else ""
    sp = os.path.join(outdir, "summary.txt")
    if os.path.exists(sp):
        for line in open(sp):
            p = line.split()
            if len(p) == 2:
                res[p[0]] = p[1]
    return res


def run_one(svdir, force):
    name = os.path.basename(svdir)
    sv = os.path.join(svdir, "DotUnit.sv")
    outdir = os.path.join(ROOT, "synth", name)
    if os.path.exists(os.path.join(outdir, "summary.txt")) and not force:
        return name, parse(outdir), None
    os.makedirs(outdir, exist_ok=True)
    log = os.path.join(outdir, "vivado.log")
    cmd = [VIVADO, "-mode", "batch", "-nojournal", "-notrace",
           "-source", os.path.join(ROOT, "scripts", "synth_one.tcl"),
           "-tclargs", sv, outdir, "DotUnit"]
    with open(log, "w") as f:
        r = subprocess.run(cmd, stdout=f, stderr=subprocess.STDOUT, cwd=outdir)
    if r.returncode != 0:
        return name, parse(outdir), f"exit {r.returncode}"
    return name, parse(outdir), None


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--glob", default="generated/sv/*")
    ap.add_argument("--jobs", type=int, default=2)
    ap.add_argument("--force", action="store_true")
    ap.add_argument("--out", default="synth/results.csv")
    args = ap.parse_args()

    dirs = sorted(d for d in glob.glob(os.path.join(ROOT, args.glob)) if os.path.isdir(d))
    print(f"{len(dirs)} designs, {args.jobs} jobs")
    rows = []
    with ThreadPoolExecutor(max_workers=args.jobs) as ex:
        futs = {ex.submit(run_one, d, args.force): d for d in dirs}
        for fut in as_completed(futs):
            name, res, err = fut.result()
            print(f"{name}: lut={res.get('lut')} ff={res.get('ff')} dsp={res.get('dsp')} "
                  f"dp={res.get('datapath_ns')}" + (f" ERR={err}" if err else ""))
            rows.append(dict(name=name, **res, error=err or ""))
    rows.sort(key=lambda r: r["name"])
    os.makedirs(os.path.dirname(os.path.join(ROOT, args.out)), exist_ok=True)
    with open(os.path.join(ROOT, args.out), "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=["name", "lut", "lut_logic", "ff", "dsp",
                                          "datapath_ns", "logic_levels", "error"])
        w.writeheader()
        w.writerows(rows)
    print("wrote", args.out)


if __name__ == "__main__":
    main()
