# NVIDIA Tensor Core FDPA — Chisel model

A parameterised, fully combinational Chisel implementation of the fused
dot-product-accumulate (FDPA) datapath used by NVIDIA Tensor Cores, together
with a bit-exact MMA-Sim reference model and a Vivado area/delay sweep from
Volta to data-center Blackwell.

* dot width: 4 / 8 / 16 / 32 / 64
* inputs: TF32, FP16, BF16, FP8 (E4M3/E5M2), FP6 (E3M2/E2M3), FP4
* accumulator/output: FP32 or FP16
* MMA-Sim parameters: `F`, `rho`, `e_zero`; MX block scales; GST groups of 16
* 42 presets, 84,996 vectors, 0 mismatches against MMA-Sim
* no pipeline registers: synthesis reports LUT/DSP and combinational delay

## Build and test

Requires JDK 21+, Mill 1.x, Verilator 5+, Python 3.13 with PyTorch, NumPy and
[MMA-Sim](https://github.com/microsoft/MMA-Sim), and Vivado for synthesis
(`vivado` in `PATH`, or set `VIVADO=/path/to/vivado`).

```bash
mill tc.runMain tc.Generate generated
PYTHONPATH=$HOME/MMA-Sim/src/mmasim TORCH_EXTENSIONS_DIR=$PWD/.cache/torch_ext \
  python3 python/mmagen/gen_vectors.py --random 2000
mill tc.runMain tc.GoldenCheck vectors
TC_VECDIR=$PWD/vectors mill tc.test
```

## Area/delay sweep

```bash
python3 scripts/sweep.py --jobs 2
python3 scripts/analyze.py
python3 scripts/plots.py
```

Results and figures are written to `out/analysis/` (git-ignored).

## Layout

```
tc/src/main/scala/tc/   DotUnit, configs, Golden model, generator
tc/test/src/scala/tc/   ChiselSim tests
python/mmagen/          MMA-Sim vector generation
scripts/                synthesis and analysis
```

## Notes

* The unit models one output element (`C += Σ a_k b_k`), not a full MMA tile.
* Area and delay are post-synthesis estimates on a 28 nm Artix-7
  (`xc7a200tfbg676-1`), not ASIC numbers.
* Scope is data-center NVIDIA Tensor Cores: FP64 and RTX Blackwell are not covered.
* `generated/`, `vectors/`, `synth/`, and `out/` are regenerable and ignored.

## License

MIT. See [LICENSE](LICENSE).
