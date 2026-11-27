package tc // Chisel hardware for one MMA-Sim FDPA step.

import chisel3._         // UInt/SInt/Bool/Wire/Vec/Cat and RawModule.
import chisel3.util._    // VecInit, PriorityEncoder, Reverse and log2Ceil.
import chisel3.dontTouch // Keep every node of the balanced adder tree.

/** Decoded view of one operand, shared by all formats.
  *
  * A finite value is `(-1)^sign * sig * 2^(exp - mBits)`.
  */
class Decoded(val sigW: Int, val expW: Int) extends Bundle { // Decoded operand.
  val sign = Bool()         // Sign bit (false for unsigned formats).
  val sig = UInt(sigW.W)    // Normalised significand, implicit bit included.
  val exp = SInt(expW.W)    // Unbiased exponent field used for alignment.
  val zero = Bool()         // The encoded value is exactly zero.
  val inf = Bool()          // The encoded value is +/- infinity.
  val nan = Bool()          // The encoded value is NaN.
}

/** One summand of the FDPA (a product, a GST group, or the accumulator). */
class TermVal(val nW: Int, val expW: Int) extends Bundle { // One summand.
  val n = UInt(nW.W)        // Significand magnitude after the constant-base shift.
  val e = SInt(expW.W)      // MMA-Sim exponent field of this term.
  val neg = Bool()          // Whether the term is subtracted.
  val zero = Bool()         // Term is zero (or special, and therefore bypassed).
  val inf = Bool()          // Term is an infinity.
  val nan = Bool()          // Term is a NaN.
}

/** Stage-A output: decoded/multiplied terms plus the maximum exponent. */
class TermsPipe(val nTerms: Int, val nW: Int, val expW: Int) extends Bundle { // Stage A.
  val t = Vec(nTerms, new TermVal(nW, expW)) // One entry per summand.
  val eMax = SInt(expW.W)                     // Maximum term exponent.
  val nan = Bool()                            // Any NaN or +/-inf conflict.
  val posInf = Bool()                         // At least one +inf term.
  val negInf = Bool()                         // At least one -inf term.
}

/** Stage-B output: two's-complement terms aligned to the 2^(eMax-F) grid. */
class AlignedPipe(val nTerms: Int, val accW: Int, val expW: Int) extends Bundle { // Stage B.
  val v = Vec(nTerms, SInt(accW.W)) // Aligned signed summands.
  val eMax = SInt(expW.W)            // Exponent shared by all summands.
  val nan = Bool()                   // NaN/Inf conflict flag.
  val posInf = Bool()                // +inf flag.
  val negInf = Bool()                // -inf flag.
}

/** Stage-C output: exact fixed-point sum and the carried control flags. */
class SumPipe(val accW: Int, val expW: Int) extends Bundle { // Stage C.
  val s = SInt(accW.W)       // Exact two's-complement sum of all terms.
  val eMax = SInt(expW.W)    // Exponent of the fixed-point grid.
  val nan = Bool()           // NaN/Inf conflict flag.
  val posInf = Bool()        // +inf flag.
  val negInf = Bool()        // -inf flag.
}

/** One T-/ST-/GST-FDPA step, bit-exact with MMA-Sim.
  *
  * Hardware structure:
  *   A: decode, exact significand multiply (or exact FP4 group dot), exponent add,
  *      e_max and the constant-base (pre-)shift
  *   B: truncating alignment to the 2^(e_max-F) grid
  *   C: balanced exact fixed-point adder tree
  *   D: normalise and round to the output format
  *
  * The unit is fully combinational: there are no registers and no clock/reset.
  */
class DotUnit(val cfg: DotConfig) extends RawModule { // One FDPA step.
  private val p = cfg.p                              // Number of fused products.
  private val expW = cfg.expBits                     // Width of an exponent field.
  private val nTerms = cfg.nTerms                    // Products/groups plus C.
  private val aW = cfg.magBits                       // Width of one pre-aligned term.
  private val accW = cfg.accBits                     // Width of the exact sum.
  private val sw = cfg.scaleFmt.map(_.pw).getOrElse(1) // One block-scale port width.
  private val nB = cfg.nBlocks                       // Number of scale blocks.
  private val nBlkPort = math.max(nB, 1)             // At least one dummy port.
  private val oM = cfg.dFmt.mBits                    // Output fraction bits.
  private val M = cfg.rho.mBits                      // Rounding-target fraction bits.
  private val Eb = cfg.rho.eBits                     // Rounding-target exponent bits.
  private val eMin = 1 - cfg.rho.bias                // Minimum normal output exponent.
  private val eMaxOut = (1 << Eb) - 2 - cfg.rho.bias // Maximum finite output exponent.
  private val isRne = cfg.rho == RNE_FP16            // RNE-FP16 vs. RZ variants.

  val io = IO(new Bundle { // Packed operand/result ports.
    val a = Input(UInt((p * cfg.aFmt.pw).W))      // P packed A operands.
    val b = Input(UInt((p * cfg.bFmt.pw).W))      // P packed B operands.
    val c = Input(UInt(cfg.cFmt.pw.W))            // Incoming accumulator.
    val alpha = Input(UInt((nBlkPort * sw).W))    // Per-block alpha scales.
    val beta = Input(UInt((nBlkPort * sw).W))     // Per-block beta scales.
    val d = Output(UInt(cfg.dWidth.W))            // One FDPA result.
  }) // End of the IO bundle.

  /** Extract lane `i` from a packed operand; lane 0 is in the LSBs. */
  private def lane(x: UInt, i: Int, w: Int): UInt = x(i * w + w - 1, i * w) // Extract lane i.

  /** Decode one operand of format `f` into (sign, sig, exp, flags).
    *
    * Subnormals keep the format's minimum exponent and use the raw fraction as
    * the significand; zeros are folded into `e_zero` by the caller.
    */
  private def decode(raw: UInt, f: FloatFmt): Decoded = { // Operand decoder.
    val r = Wire(new Decoded(f.mBits + 1, expW)) // Result bundle of this decode.
    val logical = if (f.droppedLsb > 0) raw(f.pw - 1, f.droppedLsb) else raw // TF32 truncation.
    if (f.unsigned) { // Unsigned E8M0 scale.
      // E8M0 block scale: 0xFF is NaN, every other code is 2^(code-127).
      r.sign := false.B                             // E8M0 has no sign bit.
      r.sig := 1.U                                  // E8M0 significand is always 1.
      r.exp := logical.pad(expW).asSInt - 127.S     // Unbiased E8M0 exponent.
      r.zero := false.B                             // E8M0 has no zero encoding.
      r.inf := false.B                              // E8M0 has no infinity.
      r.nan := logical === 0xff.U                   // Only 0xFF is NaN.
    } else { // Signed / sign-ignored float formats.
      val sign = if (f.signIgnored) false.B else logical(f.width - 1) // Unsigned scales mask the sign.
      val eField = logical(f.width - 2, f.mBits)                      // Raw biased exponent field.
      val frac = logical(f.mBits - 1, 0)                              // Raw fraction field.
      val allExp = eField === ((1 << f.eBits) - 1).U                  // Exponent field is all ones.
      val maxFrac = (1 << f.mBits) - 1                                // All-ones fraction value.
      val isInf = f.hasInf.B && allExp && frac === 0.U                // IEEE infinity.
      val isNan = f.hasNaN.B && allExp && // NaN requires the max exponent.
        (if (f.nanOnlyAllOnes) frac === maxFrac.U else frac =/= 0.U)  // Format-specific NaN.
      val isZero = !isInf && !isNan && eField === 0.U && frac === 0.U // Exact zero.
      val isSub = !isInf && !isNan && eField === 0.U && frac =/= 0.U  // Subnormal.
      r.sign := sign                                                  // Keep the decoded sign.
      r.sig := Mux( // Significand selection.
        isSub,                          // Subnormal: no implicit leading one.
        frac.pad(f.mBits + 1),          // Use the raw fraction as significand.
        Mux(isZero, 0.U, Cat(1.U(1.W), frac)) // Normal/zero significand.
      ) // End of the significand mux.
      r.exp := Mux( // Exponent selection.
        isZero || isSub,                      // Zero and subnormal use the minimum exponent.
        (1 - f.bias).S(expW.W),               // e_min = 1 - bias.
        eField.pad(expW).asSInt - f.bias.S    // Biased field to unbiased exponent.
      ) // End of the exponent mux.
      r.zero := isZero                        // Publish the zero flag.
      r.inf := isInf                          // Publish the infinity flag.
      r.nan := isNan                          // Publish the NaN flag.
    }
    r // Return the decoded operand.
  }

  /** Truncate or zero-extend an unsigned value to exactly `w` bits. */
  private def fit(x: UInt, w: Int): UInt = // Fit to w bits.
    if (x.getWidth >= w) x(w - 1, 0) else x.pad(w) // Slice wide values, pad narrow ones.

  /** Apply the constant `base` shift, truncating toward zero (RZ).
    *
    * The variable alignment is then a right shift by `e_max - e`, which is
    * equivalent to the two-sided shift in MMA-Sim but cheaper in hardware.
    */
  private def preShift(x: UInt, base: Int): UInt = { // Constant-base shift.
    if (base >= 0) fit(x << base, aW)                                   // Left shift and truncate.
    else fit(x.pad(math.max(x.getWidth, aW)) >> (-base), aW)           // Right shift with RZ.
  }

  // ---------------------------------------------------------------- stage A
  val terms = Wire(Vec(nTerms, new TermVal(aW, expW))) // One term per summand.

  /** Dummy decoded scale used when the preset has no block scaling. */
  def zeroDec(): Decoded = { // Dummy decode for unscaled presets.
    val d = Wire(new Decoded(cfg.scaleFmt.map(_.mBits + 1).getOrElse(1), expW)) // Dummy bundle.
    d.sign := false.B // No sign.
    d.sig := 0.U      // Zero significand.
    d.exp := 0.S      // Zero exponent.
    d.zero := true.B  // Mark as zero so it is never used.
    d.inf := false.B  // Not infinity.
    d.nan := false.B  // Not NaN.
    d                 // Return the dummy decode.
  }
  val alphaD = VecInit((0 until nBlkPort).map { i => // Decode every alpha block.
    if (nB > 0) decode(lane(io.alpha, i, sw), cfg.scaleFmt.get) else zeroDec() // Real or dummy.
  }) // End of alpha decoding.
  val betaD = VecInit((0 until nBlkPort).map { i => // Decode every beta block.
    if (nB > 0) decode(lane(io.beta, i, sw), cfg.scaleFmt.get) else zeroDec() // Real or dummy.
  }) // End of beta decoding.

  if (cfg.group > 1) { // GST path.
    // GST-FDPA: each group of G FP4 products is an exact integer dot.
    val G = cfg.group // GST group size (16 for the NVIDIA formats).
    for (g <- 0 until cfg.nGroups) { // One group term per iteration.
      val pgPairs = (0 until G).map { k => // Exact product of one FP4 pair.
        val ai = decode(lane(io.a, g * G + k, cfg.aFmt.pw), cfg.aFmt) // Decode A lane.
        val bi = decode(lane(io.b, g * G + k, cfg.bFmt.pw), cfg.bFmt) // Decode B lane.
        val sa = ai.sig << ai.exp.asUInt(1, 0) // 2 * value: integer magnitude of A.
        val sb = bi.sig << bi.exp.asUInt(1, 0) // 2 * value: integer magnitude of B.
        val as = sa.pad(5).asSInt              // Signed 5-bit A integer.
        val bs = sb.pad(5).asSInt              // Signed 5-bit B integer.
        val pv = as * bs                       // Exact integer product.
        val zero = ai.zero || bi.zero          // Product is zero if an input is zero.
        (Mux(ai.sign ^ bi.sign, -pv, pv), zero) // Signed product and its zero flag.
      }
      val prods = pgPairs.map(_._1)              // Products for the integer dot.
      val allProdZero = pgPairs.map(_._2).reduce(_ && _) // All products are zero.
      val pg = treeSum(prods, 10 + log2Ceil(G)) // Exact integer group dot.
      val blk = g * G / cfg.blockSize           // Which block scale this group uses.
      val san = alphaD(blk)                     // Decoded alpha of that block.
      val sbn = betaD(blk)                      // Decoded beta of that block.
      val scaleNan = san.nan || sbn.nan         // NaN scale poisons the group.
      val scaleZero = san.zero || sbn.zero      // Zero scale flushes the group.
      // MMA-Sim applies e_zero only for an all-zero product group; a group dot
      // that cancels to zero still contributes its scale exponent to e_max.
      val zero = allProdZero || scaleNan || scaleZero // Group is a zero term.
      val neg = pg < 0.S                        // Group sign.
      val absPg = Mux(neg, (-pg).asUInt, pg.asUInt) // |Pg| for significand scaling.
      val scaleSig = san.sig * sbn.sig          // Product of both scale significands.
      val nFull = absPg * scaleSig              // Unshifted group significand.
      terms(g).n := Mux(zero, 0.U, preShift(nFull, cfg.groupBase)) // Constant-base shift.
      terms(g).e := Mux(zero, cfg.eZero.S, (san.exp +& sbn.exp).apply(expW - 1, 0).asSInt) // Scale exponent.
      terms(g).neg := neg                       // Group sign.
      terms(g).zero := zero                     // Zero-term flag.
      terms(g).inf := false.B                   // FP4 groups cannot be infinite.
      terms(g).nan := scaleNan                  // Only the scale can be NaN.
    }
  } else { // T-/ST-FDPA path.
    for (k <- 0 until p) { // One term per product for T-/ST-FDPA.
      val ai = decode(lane(io.a, k, cfg.aFmt.pw), cfg.aFmt) // Decode A lane.
      val bi = decode(lane(io.b, k, cfg.bFmt.pw), cfg.bFmt) // Decode B lane.
      val scaleNan = if (nB > 0) alphaD(k / cfg.blockSize).nan || betaD(k / cfg.blockSize).nan else false.B // NaN scale.
      val scaleZero = if (nB > 0) alphaD(k / cfg.blockSize).zero || betaD(k / cfg.blockSize).zero else false.B // Zero scale.
      val scaleE = // Exponent contribution of the two block scales.
        if (nB > 0) alphaD(k / cfg.blockSize).exp +& betaD(k / cfg.blockSize).exp // Real scales.
        else 0.S(expW.W)                                                          // No scaling.
      val prodNan = ai.nan || bi.nan || (ai.inf && bi.zero) || (bi.inf && ai.zero) || // NaN product/scale.
        scaleNan || (scaleZero && (ai.inf || bi.inf))                                 // Scale edge cases.
      val prodInf = !prodNan && (ai.inf || bi.inf) // Infinite product unless NaN wins.
      val prodZero = ai.zero || bi.zero || scaleZero // Exact zero product.
      val eRaw = ai.exp +& bi.exp +& scaleE          // Unbiased product exponent.
      val special = prodNan || prodInf               // Term that bypasses the finite sum.
      terms(k).n := Mux(special || prodZero, 0.U, preShift(ai.sig * bi.sig, cfg.productBase)) // Product significand.
      terms(k).e := Mux( // Exponent selection.
        special || prodZero,          // Special and zero terms use e_zero.
        cfg.eZero.S,                  // MMA-Sim's e_zero.
        eRaw.apply(expW - 1, 0).asSInt // Truncated product exponent.
      ) // End of the exponent mux.
      terms(k).neg := ai.sign ^ bi.sign // Product sign.
      terms(k).zero := special || prodZero // Zero-term flag.
      terms(k).inf := prodInf              // Infinity flag.
      terms(k).nan := prodNan              // NaN flag.
    }
  }

  // The accumulator is the last summand and uses the same alignment machinery.
  {
    val ci = decode(io.c, cfg.cFmt) // Decode the incoming accumulator.
    val special = ci.inf || ci.nan   // Inf/NaN accumulators bypass the finite sum.
    terms(nTerms - 1).n := Mux(ci.zero || special, 0.U, preShift(ci.sig, cfg.cBase)) // Accumulator significand.
    terms(nTerms - 1).e := Mux(ci.zero || special, cfg.eZero.S, ci.exp) // Accumulator exponent.
    terms(nTerms - 1).neg := ci.sign                                    // Accumulator sign.
    terms(nTerms - 1).zero := ci.zero || special                        // Zero/special flag.
    terms(nTerms - 1).inf := ci.inf                                     // Infinity flag.
    terms(nTerms - 1).nan := ci.nan                                     // NaN flag.
  }

  val nanAny = VecInit(terms.map(_.nan)).reduce(_ || _)           // Any NaN term.
  val posAny = VecInit(terms.map(t => t.inf && !t.neg)).reduce(_ || _) // Any +inf term.
  val negAny = VecInit(terms.map(t => t.inf && t.neg)).reduce(_ || _)  // Any -inf term.
  val eMaxRaw = treeMax(terms.map(_.e))                          // Balanced max tree.

  val aOut = Wire(new TermsPipe(nTerms, aW, expW)) // Stage-A result bundle.
  aOut.t := terms                                   // Decoded and pre-shifted terms.
  aOut.eMax := eMaxRaw                              // Maximum term exponent.
  aOut.nan := nanAny || (posAny && negAny)          // NaN, or +inf and -inf together.
  aOut.posInf := posAny                             // Positive-infinity flag.
  aOut.negInf := negAny                             // Negative-infinity flag.

  // ---------------------------------------------------------------- stage B
  val alignOut = Wire(new AlignedPipe(nTerms, accW, expW)) // Stage-B result bundle.
  alignOut.eMax := aOut.eMax                               // Carry the common exponent.
  alignOut.nan := aOut.nan                                 // Carry the NaN flag.
  alignOut.posInf := aOut.posInf                           // Carry +inf.
  alignOut.negInf := aOut.negInf                           // Carry -inf.
  for (k <- 0 until nTerms) {                              // Align every term.
    val t = aOut.t(k)                                      // Term to align.
    val diff = aOut.eMax - t.e                             // Non-negative exponent difference.
    val aligned = Mux( // Saturating alignment shift.
      diff >= aW.S,                                        // Shift exceeds the term width.
      0.U,                                                 // Entire term is truncated away.
      (t.n.pad(math.max(t.n.getWidth, aW)) >> diff.asUInt(5, 0))(aW - 1, 0) // RZ alignment.
    ) // End of the alignment mux.
    val aS = aligned.pad(accW).asSInt                      // Zero-extend to the sum width.
    alignOut.v(k) := Mux(t.neg, (0.S(accW.W) - aS), aS)    // Apply the term sign.
  }

  // ---------------------------------------------------------------- stage C
  val sumOut = Wire(new SumPipe(accW, expW))  // Stage-C result bundle.
  sumOut.s := treeSum(alignOut.v, accW)       // Exact balanced fixed-point sum.
  sumOut.eMax := alignOut.eMax                // Carry the grid exponent.
  sumOut.nan := alignOut.nan                  // Carry the NaN flag.
  sumOut.posInf := alignOut.posInf            // Carry +inf.
  sumOut.negInf := alignOut.negInf            // Carry -inf.

  // ---------------------------------------------------------------- stage D
  val s = sumOut.s                                  // Exact fixed-point sum.
  val isNeg = s < 0.S                               // Sign of the result.
  val mag = Mux(isNeg, (0.S(accW.W) - s).asUInt, s.asUInt) // Absolute value.
  val zeroS = mag === 0.U                           // Exact zero sum.
  val msb = (accW - 1).U - PriorityEncoder(Reverse(mag)) // Index of the leading one.
  val eVal = sumOut.eMax - cfg.fBits.S + msb.pad(expW).asSInt // Unbiased result exponent.

  /** Shift `x` by signed `sh` to produce a `w`-bit magnitude (left if sh<=0). */
  def shiftToMag(x: UInt, sh: SInt, w: Int): UInt = { // RZ shifter.
    val left = sh <= 0.S                 // Non-positive shift means left shift.
    val l = (-sh).asUInt                 // Left-shift amount.
    val r = sh.asUInt                    // Right-shift amount.
    val xw = x.pad(math.max(x.getWidth, w)) // Wide enough for right shifts.
    val shl = (x << l(5, 0))(w - 1, 0)   // Left shift, keep w bits.
    val shr = Mux(r >= w.U, 0.U, (xw >> r(5, 0))(w - 1, 0)) // Saturating right shift.
    Mux(left, shl, shr)                  // Select the direction.
  }

  /** Round-to-nearest-even shift with guard/round/sticky and saturation. */
  def rneShift(x: UInt, sh: SInt, w: Int): UInt = { // RNE shifter.
    val left = sh <= 0.S                 // Non-positive shift means left shift.
    val l = (-sh).asUInt                 // Left-shift amount.
    val r = sh.asUInt                    // Right-shift amount.
    val sat = r >= accW.U                // Shift larger than the whole sum.
    val xw = x.pad(math.max(x.getWidth, accW)) // Wide enough for right shifts.
    val q0 = Mux(sat, 0.U, (xw >> r(5, 0))(w - 1, 0)) // Truncated quotient.
    val mask = ((1.U(accW.W) << r(5, 0)) - 1.U)        // Bits below the quotient.
    val rem = x & mask                                 // Guard/round/sticky bits.
    val half = (1.U(accW.W) << (r(5, 0) - 1.U))        // Half-ulp position.
    val up = (rem > half) || ((rem === half) && q0(0)) // RNE decision.
    val qr = Mux(sat, 0.U, (q0 +& up)(w - 1, 0))       // Saturate or keep the rounded value.
    val shl = (x << l(5, 0))(w - 1, 0)                 // Exact left shift.
    Mux(left, shl, qr)                                 // Select the direction.
  }

  val shN = msb.pad(expW + 1).asSInt - M.S              // Normal-path shift (to M fraction bits).
  val subShift = (eMin - M).S - (sumOut.eMax - cfg.fBits.S) // Subnormal-grid shift.
  val normalPath = eVal >= eMin.S                       // Result is in the normal range.
  val qN = if (isRne) rneShift(mag, shN, M + 2) else shiftToMag(mag, shN, M + 2) // Normal quotient.
  val qS = if (isRne) rneShift(mag, subShift, M + 2) else shiftToMag(mag, subShift, M + 1) // Subnormal quotient.

  val (normalFinal, eFinal, qFinal, over) = // RZ/RNE result tuple.
    if (isRne) { // RNE-FP16 path.
      val carryN = qN(M + 1)                            // RNE rounding carried into bit M+1.
      val eN = eVal + Mux(carryN, 1.S, 0.S)             // Bump the normal exponent.
      val qN2 = Mux(carryN, (qN >> 1), qN)              // Renormalise after carry.
      val carryS = qS(M)                                // Subnormal rounded up to the normal minimum.
      val nf = normalPath || carryS                     // Final result is normal.
      val ef = Mux(normalPath, eN, eMin.S)              // Final exponent.
      val qf = Mux(normalPath, qN2, Mux(carryS, (1 << M).U, qS)) // Final quotient.
      val ov = normalPath && (eN > eMaxOut.S)           // RNE overflow to infinity.
      (nf, ef, qf, ov)                                  // Return the RNE tuple.
    } else { // RZ-FP32 / RZ-E8M13 result.
      (normalPath, eVal, Mux(normalPath, qN, qS), normalPath && (eVal > eMaxOut.S)) // RZ tuple.
    }

  val expField = Mux(normalFinal, ((eFinal + cfg.rho.bias.S).asUInt)(Eb - 1, 0), 0.U(Eb.W)) // Biased output exponent.
  val frac = qFinal(M - 1, 0)                      // Output fraction bits.
  val fracOut = (frac << (oM - M))(oM - 1, 0)      // Place the fraction in the container.
  val zeroOut = zeroS || (!normalFinal && qFinal === 0.U) // Result underflowed to zero.
  val dFinite = Cat(isNeg && !zeroS, expField, fracOut)  // Pack sign, exponent and fraction.
  val explicitInf = sumOut.posInf || sumOut.negInf       // An input was infinite.
  val infSign = Mux(explicitInf, sumOut.negInf, isNeg)   // Infinity sign.
  val infBits = Cat( // Infinity encoding.
    infSign,                        // Infinity sign.
    ((1 << Eb) - 1).U(Eb.W),        // All-ones exponent field.
    0.U(oM.W)                       // Zero fraction.
  ) // End of the infinity encoding.
  val nanBits = ((BigInt(1) << (cfg.dWidth - 1)) - 1).U(cfg.dWidth.W) // Canonical NaN encoding.
  val isInf = sumOut.posInf || sumOut.negInf || (over && !zeroS) // Any infinity/overflow.
  val dComb = Mux( // Final NaN/inf/zero/finite selection.
    sumOut.nan,                                // NaN has the highest priority.
    nanBits,                                   // Canonical NaN.
    Mux(isInf, infBits, Mux(zeroOut, 0.U(cfg.dWidth.W), dFinite)) // Inf, zero, or finite.
  ) // End of the result mux.
  io.d := dComb                                // Drive the combinational result.

  /** Balanced two-input adder tree with explicit per-level truncation. */
  private def treeSum(xs: Seq[SInt], w: Int): SInt = { // Balanced adder tree.
    if (xs.length == 1) xs.head                 // Single node: done.
    else { // More than one node in the tree.
      val next = xs.grouped(2).map {             // Pair adjacent nodes.
        case Seq(a, b) =>                        // Two nodes: add them.
          val sum = a +& b                       // One extra bit catches the carry.
          val s = Wire(SInt(w.W))                // Truncated node wire.
          s := (if (sum.getWidth > w) sum(w - 1, 0) else sum.pad(w)).asSInt // Fit to w bits.
          dontTouch(s) // keep the reduction balanced through synthesis
          s                                      // Return the node.
        case Seq(a) => a                         // Odd carry: pass through.
      }.toSeq // Next tree level.
      treeSum(next, w)                           // Recurse on the next level.
    }
  }

  /** Balanced two-input max tree for the exponent fields. */
  private def treeMax(xs: Seq[SInt]): SInt = { // Balanced max tree.
    if (xs.length == 1) xs.head                  // Single node: done.
    else { // More than one node in the tree.
      val next = xs.grouped(2).map {              // Pair adjacent nodes.
        case Seq(a, b) => Mux(a > b, a, b)        // Keep the larger exponent.
        case Seq(a)    => a                       // Odd carry: pass through.
      }.toSeq // Next tree level.
      treeMax(next)                               // Recurse on the next level.
    }
  }
}
