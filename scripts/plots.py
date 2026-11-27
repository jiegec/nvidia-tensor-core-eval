#!/usr/bin/env python3
"""Make report figures for the combinational dot unit."""
import csv, os
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
rows = list(csv.DictReader(open(os.path.join(ROOT, "out", "analysis", "area_latency.csv"))))

def f(r, k):
    try:
        return float(r[k])
    except Exception:
        return None

def params(r):
    sc = "" if r["scale"] == "none" else f", {r['scale']}×{r['block']}"
    return f"P{r['p']} F{r['F']} {r['a']}→{r['d']} {r['rho']}{sc}"

def label(r):
    return f"{r['name']}\n{params(r)}"

out = os.path.join(ROOT, "out", "analysis")
os.makedirs(out, exist_ok=True)

# 1. LUT per MAC
sel = [r for r in rows if r["d"] == "f32" and f(r, "lut_per_mac")]
sel.sort(key=lambda r: f(r, "lut_per_mac"))
fig, ax = plt.subplots(figsize=(10.5, 0.36 * len(sel) + 2.0))
vals = [f(r, "lut_per_mac") for r in sel]
bars = ax.barh([label(r) for r in sel], vals, color="#4C78A8")
for b, v in zip(bars, vals):
    ax.text(v + 3, b.get_y() + b.get_height() / 2, f"{v:.0f}", va="center", fontsize=8)
ax.set_xlabel("LUT per MAC (= LUT / P)")
ax.set_title("Area efficiency by preset (FP32 accumulate)\n"
             "labels: dot width P, internal precision F, input→output, rounding, scale",
             fontsize=10)
ax.tick_params(axis="y", labelsize=7.5)
ax.set_xlim(0, max(vals) * 1.12)
plt.tight_layout()
plt.savefig(os.path.join(out, "fig_lut_per_mac.png"), dpi=160)
plt.close()

# 2. combinational critical-path delay
sel = [r for r in rows if f(r, "comb_ns")]
sel.sort(key=lambda r: f(r, "comb_ns"))
fig, ax = plt.subplots(figsize=(10.5, 0.36 * len(sel) + 2.0))
vals = [f(r, "comb_ns") for r in sel]
bars = ax.barh([label(r) for r in sel], vals,
               color=["#F58518" if r["d"] == "f16" else "#54A24B" for r in sel])
for b, v in zip(bars, vals):
    ax.text(v + 0.5, b.get_y() + b.get_height() / 2, f"{v:.1f}", va="center", fontsize=8)
ax.set_xlabel("combinational data-path delay (ns), Artix-7 -1")
ax.set_title("Post-synthesis combinational delay (orange = FP16 accumulate)\n"
             "labels: P, F, input→output, rounding", fontsize=10)
ax.tick_params(axis="y", labelsize=7.5)
ax.set_xlim(0, max(vals) * 1.15)
plt.tight_layout()
plt.savefig(os.path.join(out, "fig_comb_delay.png"), dpi=160)
plt.close()

# 3. area vs dot width, annotated with F/format
fig, (ax1, ax2, ax3) = plt.subplots(1, 3, figsize=(13.5, 4.4))
names16 = ["volta_f16_f32", "turing_f16_f32", "hopper_f16_f32"]
pts = [r for r in rows if r["name"] in names16]
pts.sort(key=lambda r: int(r["p"]))
if pts:
    p = [int(r["p"]) for r in pts]
    lut = [f(r, "lut") for r in pts]
    pm = [f(r, "lut_per_mac") for r in pts]
    ax1.plot(p, lut, "o-", color="#4C78A8")
    for r, x, y in zip(pts, p, lut):
        ax1.annotate(f"P={x}\nF={r['F']}", (x, y), textcoords="offset points",
                     xytext=(0, 10), ha="center", fontsize=8)
    ax1.set_xticks(p)
    ax1.set_xlabel("dot width P")
    ax1.set_ylabel("LUT")
    ax1.set_ylim(min(lut) * 0.85, max(lut) * 1.15)
    ax1.set_title("FP16→FP32: LUT vs dot width\n(Volta/Turing/Hopper, F=23/24/25)", fontsize=9)
    ax1.grid(alpha=0.25)

    ax2.plot(p, pm, "s-", color="#E45756")
    for r, x, y in zip(pts, p, pm):
        ax2.annotate(f"{y:.0f}\nP={x},F={r['F']}", (x, y), textcoords="offset points",
                     xytext=(0, 10), ha="center", fontsize=8, color="#B23A48")
    ax2.set_xticks(p)
    ax2.set_xlabel("dot width P")
    ax2.set_ylabel("LUT per MAC")
    ax2.set_ylim(min(pm) * 0.82, max(pm) * 1.18)
    ax2.set_title("FP16→FP32: area efficiency\n(lower is better)", fontsize=9)
    ax2.grid(alpha=0.25)

names8 = ["ada_fp8_e4m3_f32", "hopper_fp8_e4m3_f32", "blackwell_fp8_e4m3_f32"]
pts = [r for r in rows if r["name"] in names8]
if pts:
    xs = [f"{r['name'].split('_')[0]}\nP{r['p']} F{r['F']}" for r in pts]
    lut = [f(r, "lut") for r in pts]
    bars = ax3.bar(xs, lut, color=["#72B7B2", "#72B7B2", "#F58518"])
    for b, r, v in zip(bars, pts, lut):
        ax3.text(b.get_x() + b.get_width() / 2, v + 80,
                 f"{v:.0f} LUT\n{v/int(r['p']):.0f}/MAC", ha="center", fontsize=8)
    ax3.set_ylabel("LUT")
    ax3.set_title("FP8→FP32: dot width and F\n(Ada P16/F13, Hopper P32/F13, Blackwell P32/F25)", fontsize=9)
    ax3.set_ylim(0, max(lut) * 1.22)
    ax3.grid(alpha=0.25, axis="y")
plt.tight_layout()
plt.savefig(os.path.join(out, "fig_area_vs_dot.png"), dpi=160)
plt.close()

# 4. area vs combinational delay (one FDPA step)
fig, ax = plt.subplots(figsize=(8.4, 5.4))
for i, r in enumerate(rows):
    x, y = f(r, "lut"), f(r, "comb_ns")
    if x and y:
        ax.scatter(x, y, s=34, c="#4C78A8")
        ax.text(x + (6 if i % 2 == 0 else -6), y, f"P{r['p']}/F{r['F']}",
                fontsize=6.5, alpha=0.85, ha="left" if i % 2 == 0 else "right",
                va="bottom" if i % 3 else "top")
ax.set_xlabel("LUT per output unit")
ax.set_ylabel("combinational delay per FDPA step (ns)")
ax.set_title("Area vs combinational delay\npoint labels: P / F", fontsize=10)
ax.grid(alpha=0.25)
plt.tight_layout()
plt.savefig(os.path.join(out, "fig_area_comb_delay.png"), dpi=160)
plt.close()
print("wrote figures")
