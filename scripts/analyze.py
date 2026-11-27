#!/usr/bin/env python3
"""Join the manifest with the synthesis results and emit area/delay tables."""
import csv
import json
import os

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def load_csv(path):
    if not os.path.exists(path):
        return {}
    with open(path) as f:
        return {row["name"]: row for row in csv.DictReader(f)}


def num(x):
    try:
        if x is None or x == "" or x in ("NA", "inf"):
            return None
        return float(x)
    except ValueError:
        return None


def main():
    manifest = json.load(open(os.path.join(ROOT, "generated", "configs.json")))["configs"]
    synth = load_csv(os.path.join(ROOT, "synth", "results.csv"))
    rows = []
    for c in manifest:
        n = c["name"]
        s = synth.get(n)
        comb = num(s["datapath_ns"]) if s else None
        row = dict(
            name=n, arch=c["arch"], mode=c["mode"], a=c["a"], b=c["b"],
            c=c["c"], d=c["d"], p=c["p"], F=c["F"], rho=c["rho"], scale=c["scale"],
            block=c["block"], group=c["group"], k=c["k"],
            lut=num(s["lut"]) if s else None,
            ff=num(s["ff"]) if s else None,
            dsp=num(s["dsp"]) if s else None,
            comb_ns=comb,
            lut_per_mac=(num(s["lut"]) / c["p"]) if s and num(s["lut"]) else None,
        )
        rows.append(row)

    cols = ["name", "arch", "mode", "a", "b", "c", "d", "p", "F", "rho", "scale",
            "block", "group", "k", "lut", "ff", "dsp", "comb_ns",
            "lut_per_mac"]
    outdir = os.path.join(ROOT, "out", "analysis")
    os.makedirs(outdir, exist_ok=True)
    out = os.path.join(outdir, "area_latency.csv")
    with open(out, "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=cols, extrasaction="ignore", lineterminator="\n")
        w.writeheader()
        w.writerows(rows)

    def fmt(x, nd=0):
        return "-" if x is None else f"{x:.{nd}f}"

    def table(title, pred):
        print(f"\n### {title}\n")
        print("| config | arch | in | acc | P | F | K | LUT | FF | DSP | LUT/MAC | comb delay ns |")
        print("|---|---|---|---|---|---|---|---|---|---|---|---|---|")
        for r in rows:
            if not pred(r):
                continue
            print(f"| {r['name']} | {r['arch']} | {r['a']} | {r['d']} | {r['p']} | {r['F']} | "
                  f"{r['k']} | {fmt(r['lut'])} | {fmt(r['ff'])} | {fmt(r['dsp'])} | "
                  f"{fmt(r['lut_per_mac'],1)} | {fmt(r['comb_ns'],1)} |")

    table("FP32 accumulate (RZ-FP32)", lambda r: r["d"] == "f32")
    table("FP16 accumulate (RNE-FP16)", lambda r: r["d"] == "f16")

    md = os.path.join(outdir, "tables.md")
    with open(md, "w") as f:
        f.write("# Generated area / combinational-delay tables\n\n")
        f.write("Area and delay are post-synthesis on xc7a200tfbg676-1, fully combinational "
                "(see README for methodology).\n\n")
        for title, pred in [
            ("FP32 accumulate (RZ-FP32)", lambda r: r["d"] == "f32"),
            ("FP16 accumulate (RNE-FP16)", lambda r: r["d"] == "f16"),
        ]:
            f.write(f"## {title}\n\n")
            f.write("| config | arch | in | P | F | K | LUT | FF | DSP | LUT/MAC | comb delay ns |\n")
            f.write("|---|---|---|---|---|---|---|---|---|---|---|---|\n")
            for r in rows:
                if not pred(r):
                    continue
                f.write(f"| {r['name']} | {r['arch']} | {r['a']} | {r['p']} | {r['F']} | "
                        f"{r['k']} | {fmt(r['lut'])} | {fmt(r['ff'])} | {fmt(r['dsp'])} | "
                        f"{fmt(r['lut_per_mac'],1)} | {fmt(r['comb_ns'],1)} |\n")
            f.write("\n")
    text = open(md).read().rstrip() + "\n"
    open(md, "w").write(text)
    print(f"\nwrote {out} and {md}")


if __name__ == "__main__":
    main()
