package tc

/** Bit-exact software model of MMA-Sim's T-FDPA / ST-FDPA / GST-FDPA.
  *
  * The model is written with BigInt fixed-point arithmetic so that it can be
  * used as a reference for both exhaustive random checking and hardware
  * cosimulation.
  */
object Golden {
  final case class Dec(
      sign: Boolean,
      sig: BigInt,
      exp: Int,
      zero: Boolean,
      inf: Boolean,
      nan: Boolean
  )

  final case class Term(
      n: BigInt, // magnitude of the (unscaled) significand
      e: Int, // MMA-Sim's exponent field
      base: Int, // shift base: value = n * 2^(e - base)
      neg: Boolean,
      zero: Boolean,
      inf: Boolean,
      nan: Boolean
  )

  private def rawLogical(raw: BigInt, f: FloatFmt): BigInt =
    if (f.droppedLsb > 0) raw >> f.droppedLsb else raw

  def decode(rawIn: BigInt, f: FloatFmt): Dec = {
    val raw = rawLogical(rawIn, f)
    if (f.unsigned) {
      // E8M0
      require(f.name == "e8m0")
      val e = raw.toInt
      if (e == 0xff) Dec(false, BigInt(1), 0, false, false, true)
      else Dec(false, BigInt(1), e - 127, false, false, false)
    } else {
      val bits = f.width
      val sign = !f.signIgnored && ((raw >> (bits - 1)) & 1) == 1
      val eField = ((raw >> f.mBits) & ((BigInt(1) << f.eBits) - 1)).toInt
      val frac = raw & ((BigInt(1) << f.mBits) - 1)
      val isInf = f.hasInf && eField == f.expFieldMax && frac == 0
      val maxFrac = (BigInt(1) << f.mBits) - 1
      val isNan = f.hasNaN && eField == f.expFieldMax &&
        (if (f.nanOnlyAllOnes) frac == maxFrac else frac != 0)
      if (isInf) {
        Dec(sign, BigInt(0), 0, false, true, false)
      } else if (isNan) {
        Dec(sign, BigInt(0), 0, false, false, true)
      } else if (eField == 0) {
        if (frac == 0) Dec(sign, BigInt(0), f.eMin, true, false, false)
        else Dec(sign, frac, f.eMin, false, false, false)
      } else {
        Dec(sign, (BigInt(1) << f.mBits) | frac, eField - f.bias, false, false, false)
      }
    }
  }

  private def productTerm(a: Dec, b: Dec, base: Int, zeroExp: Int): Term = {
    val nan = a.nan || b.nan || (a.inf && b.zero) || (b.inf && a.zero)
    val inf = !nan && (a.inf || b.inf)
    val zero = a.zero || b.zero
    Term(
      n = a.sig * b.sig,
      e = if (zero) zeroExp else a.exp + b.exp,
      base = base,
      neg = a.sign ^ b.sign,
      zero = zero,
      inf = inf,
      nan = nan
    )
  }

  private def cTerm(c: Dec, cfg: DotConfig): Term =
    Term(
      n = c.sig,
      e = if (c.zero) cfg.eZero else c.exp,
      base = cfg.cBase,
      neg = c.sign,
      zero = c.zero,
      inf = c.inf,
      nan = c.nan
    )

  /** truncating alignment of a magnitude to the 2^(e_max-F) grid */
  private def align(n: BigInt, e: Int, base: Int, eMax: Int): BigInt = {
    val sh = base - (eMax - e)
    if (sh >= 0) n << sh else n >> (-sh)
  }

  def eval(
      cfg: DotConfig,
      aIn: Seq[BigInt],
      bIn: Seq[BigInt],
      cIn: BigInt,
      alphaIn: Seq[BigInt] = Nil,
      betaIn: Seq[BigInt] = Nil
  ): BigInt = {
    require(aIn.length == cfg.p && bIn.length == cfg.p)
    val a = aIn.map(decode(_, cfg.aFmt))
    val b = bIn.map(decode(_, cfg.bFmt))
    val c = decode(cIn, cfg.cFmt)
    val terms: Seq[Term] =
      if (cfg.group > 1) {
        // GST-FDPA: exact per-group integer dot of E2M1 values, then F fusion.
        val groups = (0 until cfg.nGroups).map { g =>
          var pg = BigInt(0)
          for (k <- 0 until cfg.group) {
            val idx = g * cfg.group + k
            def sInt(d: Dec): BigInt = {
              val v = d.sig << d.exp // value * 2 (E2M1)
              if (d.sign) -v else v
            }
            pg += sInt(a(idx)) * sInt(b(idx))
          }
          val blk = g * cfg.group / cfg.blockSize
          val sa = decodeScale(alphaIn(blk), cfg.scaleFmt.get)
          val sb = decodeScale(betaIn(blk), cfg.scaleFmt.get)
          val nan = sa.nan || sb.nan
          // MMA-Sim applies e_zero only when every product in the group is zero;
          // a group dot that cancels to zero keeps its scale exponent.
          val allZero = (0 until cfg.group).forall { k =>
            val idx = g * cfg.group + k
            a(idx).zero || b(idx).zero
          }
          val zero = allZero || sa.zero || sb.zero
          val sSig = sa.sig * sb.sig
          val n = pg.abs * sSig
          Term(
            n = n,
            e = if (zero) cfg.eZero else sa.exp + sb.exp,
            base = cfg.groupBase,
            neg = pg < 0,
            zero = zero,
            inf = false,
            nan = nan
          )
        }
        groups :+ cTerm(c, cfg)
      } else {
        val scales: Seq[(Dec, Dec)] =
          if (cfg.scaleFmt.isEmpty) Seq.empty
          else
            (0 until cfg.p).map { k =>
              val blk = k / cfg.blockSize
              (decodeScale(alphaIn(blk), cfg.scaleFmt.get),
               decodeScale(betaIn(blk), cfg.scaleFmt.get))
            }
        val prods = (0 until cfg.p).map { k =>
          if (cfg.scaleFmt.isEmpty) productTerm(a(k), b(k), cfg.productBase, cfg.eZero)
          else {
            val (sa, sb) = scales(k)
            val nan = a(k).nan || b(k).nan || sa.nan || sb.nan ||
              (a(k).inf && b(k).zero) || (b(k).inf && a(k).zero) ||
              (sa.zero && (a(k).inf || b(k).inf)) || (sb.zero && (a(k).inf || b(k).inf))
            val inf = !nan && (a(k).inf || b(k).inf)
            val zero = a(k).zero || b(k).zero || sa.zero || sb.zero
            Term(
              n = a(k).sig * b(k).sig,
              e = if (zero) cfg.eZero else a(k).exp + b(k).exp + sa.exp + sb.exp,
              base = cfg.productBase,
              neg = a(k).sign ^ b(k).sign,
              zero = zero,
              inf = inf,
              nan = nan
            )
          }
        }
        prods :+ cTerm(c, cfg)
      }

    // ---- special values ----
    val nanOut = terms.exists(_.nan)
    val posInf = terms.exists(t => t.inf && !t.neg)
    val negInf = terms.exists(t => t.inf && t.neg)
    val canonicalNaN = (BigInt(1) << (cfg.dWidth - 1)) - 1
    val infExp: BigInt = BigInt(cfg.dFmt.expFieldMax) << cfg.dFmt.mBits
    if (nanOut || (posInf && negInf)) return canonicalNaN
    if (posInf) return infExp
    if (negInf) return (BigInt(1) << (cfg.dWidth - 1)) | infExp

    // ---- finite fused sum ----
    val eMax = terms.map(_.e).max
    var s = BigInt(0)
    for (t <- terms) {
      val mag = align(t.n, t.e, t.base, eMax)
      s += (if (t.neg) -mag else mag)
    }
    roundToOutput(cfg, s, eMax)
  }

  def decodeScale(raw: BigInt, f: FloatFmt): Dec = decode(raw, f)

  def roundToOutput(cfg: DotConfig, sIn: BigInt, eMax: Int): BigInt = {
    val width = cfg.dWidth
    if (sIn == 0) return BigInt(0)
    val neg = sIn < 0
    val mag = sIn.abs
    val msb = mag.bitLength - 1
    val eV = eMax - cfg.fBits + msb
    val outM = cfg.dFmt.mBits
    val signBit = if (neg) BigInt(1) << (width - 1) else BigInt(0)
    val infBits = signBit | (BigInt(cfg.dFmt.expFieldMax) << outM)
    val eMaxOut = (1 << cfg.rho.eBits) - 2 - cfg.rho.bias
    val eMin = 1 - cfg.rho.bias
    val M = cfg.rho.mBits

    def packNormal(e: Int, q: BigInt): BigInt = {
      val frac = q - (BigInt(1) << M)
      signBit | (BigInt(e + cfg.rho.bias) << outM) | (frac << (outM - M))
    }
    def packSub(q: BigInt): BigInt =
      signBit | (q << (outM - M))

    cfg.rho match {
      case RZ_FP32 | RZ_E8M13 =>
        if (eV >= eMin) {
          if (eV > eMaxOut) infBits
          else {
            val sh = msb - M
            val q = if (sh >= 0) mag >> sh else mag << (-sh)
            packNormal(eV, q)
          }
        } else {
          val sh = (eMin - M) - (eMax - cfg.fBits)
          val q = if (sh >= 0) mag >> sh else mag << (-sh)
          if (q == 0) BigInt(0) else packSub(q)
        }

      case RNE_FP16 =>
        def rne(m: BigInt, sh: Int): BigInt = {
          require(sh > 0)
          val q = m >> sh
          val rem = m & ((BigInt(1) << sh) - 1)
          val half = BigInt(1) << (sh - 1)
          if (rem > half || (rem == half && (q & 1) == 1)) q + 1 else q
        }
        if (eV >= eMin) {
          var e = eV
          val sh = msb - M
          var q = if (sh > 0) rne(mag, sh) else mag << (-sh)
          if (q == (BigInt(1) << (M + 1))) { q = BigInt(1) << M; e += 1 }
          if (e > eMaxOut) infBits else packNormal(e, q)
        } else {
          // target grid 2^(eMin-M) = 2^-24
          val sh = (eMin - M) - (eMax - cfg.fBits)
          val q = if (sh > 0) rne(mag, sh) else mag << (-sh)
          if (q == 0) BigInt(0)
          else if (q >= (BigInt(1) << M)) packNormal(eMin, BigInt(1) << M)
          else packSub(q)
        }
    }
  }
}
