#!/usr/bin/env python3
import json, os
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
cs = json.load(open(os.path.join(ROOT, "generated", "configs.json")))["configs"]
lines = ["# Presets\n",
         "| preset | MMA-Sim arch | instruction / shape | A | C/D | P | F | rho | scale | group | K |",
         "|---|---|---|---|---|---|---|---|---|---|---|"]
for c in cs:
    scale = "none" if c["scale"] == "none" else f"{c['scale']} / blk{c['block']}"
    lines.append(f"| {c['name']} | {c['arch'] or 'custom'} | `{c['shape'] or 'MMA_T_FDPA'}` | {c['a']} | {c['c']}/{c['d']} | "
                 f"{c['p']} | {c['F']} | {c['rho']} | {scale} | {c['group']} | {c['k']} |")
outdir = os.path.join(ROOT, "out", "analysis")
os.makedirs(outdir, exist_ok=True)
open(os.path.join(outdir, "configs.md"), "w").write("\n".join(lines) + "\n")
print("wrote out/analysis/configs.md")
