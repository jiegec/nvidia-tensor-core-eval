package tc

/** A floating-point / minifloat format.
  *
  * A finite value is represented as `(-1)^sign * sig * 2^(exp - mBits)`, where
  * `sig` is `mBits + 1` bits wide for a normal number and `mBits` bits wide for
  * a subnormal (the implicit leading one is absent).  This is exactly the
  * (significand, exponent) split used by MMA-Sim's `frexp_and_normalize`, and
  * it makes subnormal handling uniform across all formats.
  *
  * @param portWidth  width of the hardware port; tf32 is carried in an FP32
  *                   container and truncated by dropping the low 13 bits.
  * @param unsigned   no sign bit at all (E8M0)
  * @param signIgnored sign bit exists but is masked (UE4M3)
  */
final case class FloatFmt(
    name: String,
    eBits: Int,
    mBits: Int,
    bias: Int,
    portWidth: Int = -1,
    hasInf: Boolean = true,
    hasNaN: Boolean = true,
    unsigned: Boolean = false,
    signIgnored: Boolean = false,
    nanOnlyAllOnes: Boolean = false
) {
  require(eBits >= 1 && mBits >= 0)
  def width: Int = (if (unsigned) 0 else 1) + eBits + mBits
  def pw: Int = if (portWidth > 0) portWidth else width
  def eMin: Int = 1 - bias
  def eMax: Int = (1 << eBits) - 2 - bias
  def expFieldMax: Int = (1 << eBits) - 1
  /** number of low port bits that are not part of the logical format (tf32) */
  def droppedLsb: Int = pw - width
}

object Fmts {
  val f32 = FloatFmt("f32", 8, 23, 127)
  val f16 = FloatFmt("f16", 5, 10, 15)
  val bf16 = FloatFmt("bf16", 8, 7, 127)
  // TF32 is an FP32 container whose low 13 fraction bits are truncated (RZ).
  val tf32 = FloatFmt("tf32", 8, 10, 127, portWidth = 32)
  val e4m3 = FloatFmt("e4m3", 4, 3, 7, hasInf = false, nanOnlyAllOnes = true)
  // E5M2 / E2M3 are supported by the generic decode/arithmetic, but the
  // default instruction presets use E4M3 / E3M2 respectively.
  val e5m2 = FloatFmt("e5m2", 5, 2, 15)
  val e3m2 = FloatFmt("e3m2", 3, 2, 3, hasInf = false, hasNaN = false)
  val e2m3 = FloatFmt("e2m3", 2, 3, 1, hasInf = false, hasNaN = false)
  val e2m1 = FloatFmt("e2m1", 2, 1, 1, hasInf = false, hasNaN = false)
  // Block scales
  val e8m0 = FloatFmt("e8m0", 8, 0, 127, hasInf = false, hasNaN = true, unsigned = true)
  val ue4m3 = FloatFmt("ue4m3", 4, 3, 7, hasInf = false, hasNaN = true,
    signIgnored = true, nanOnlyAllOnes = true)
}

/** Output rounding / conversion mode, as used by MMA-Sim's `ldexp_and_normalize`.
  */
sealed trait RoundMode {
  def name: String
  // target significand layout used by the rounder
  def eBits: Int
  def mBits: Int
  def bias: Int
}
case object RZ_FP32 extends RoundMode {
  val name = "RZ_FP32"; val eBits = 8; val mBits = 23; val bias = 127
}
case object RZ_E8M13 extends RoundMode {
  val name = "RZ_E8M13"; val eBits = 8; val mBits = 13; val bias = 127
}
case object RNE_FP16 extends RoundMode {
  val name = "RNE_FP16"; val eBits = 5; val mBits = 10; val bias = 15
}

/** One parameterised fused dot-product-accumulate (one MMA-Sim FDPA call).
  *
  * @param p         number of multiplicand pairs fused in this step (dot width)
  * @param fBits     MMA-Sim's `F`: fractional bits of the fused sum
  * @param eZero     MMA-Sim's `e_zero`: exponent assigned to zero summands
  * @param rho       output rounding mode
  * @param scaleFmt  block-scale format, if any
  * @param blockSize block length for the block scale (32 for MX, 16 for NVFP4)
  * @param group     fused-group length for GST-FDPA (16), 1 otherwise
  * @param arch      MMA-Sim architecture name
  * @param shape     MMA-Sim instruction shape used to derive F/rho/L/e_zero
  * @param k         contraction length of that instruction
  */
final case class DotConfig(
    name: String,
    p: Int,
    aFmt: FloatFmt,
    bFmt: FloatFmt,
    cFmt: FloatFmt,
    dFmt: FloatFmt,
    fBits: Int,
    eZero: Int,
    rho: RoundMode,
    scaleFmt: Option[FloatFmt] = None,
    blockSize: Int = 0,
    group: Int = 1,
    arch: String = "",
    shape: String = "",
    k: Int = 0
) {
  require(p >= 2 && (p & (p - 1)) == 0, "dot width must be a power of two")
  require(p % group == 0)
  require(arch.nonEmpty && shape.nonEmpty, "arch/shape are required")
  require(scaleFmt.isEmpty || (blockSize > 0 && p % blockSize == 0))
  require(group == 1 || scaleFmt.nonEmpty)

  def nBlocks: Int = if (scaleFmt.isDefined) p / blockSize else 0
  def nGroups: Int = p / group
  def nTerms: Int = nGroups + 1

  /** fraction bits of one scale (used for the exponent base) */
  def scaleMantBits: Int = scaleFmt.map(_.mBits).getOrElse(0)
  /** bits needed for the product of two scale significands */
  def scaleSigBits: Int = scaleFmt.map(f => if (f.mBits == 0) 0 else f.mBits + 1).getOrElse(0)

  /** base shift for a product term: value = N * 2^(e - (mBitsA+mBitsB)) */
  def productBase: Int = fBits - aFmt.mBits - bFmt.mBits
  /** base shift for the accumulator term */
  def cBase: Int = fBits - cFmt.mBits
  /** base shift for a GST group term (includes the fp4 x2 and both scales) */
  def groupBase: Int = fBits - 2 - 2 * scaleMantBits

  /** width of the (unsigned) product significand */
  def productBits: Int = (aFmt.mBits + 1) + (bFmt.mBits + 1)
  def cBits: Int = cFmt.mBits + 1
  /** max |sum of G signed fp4 integer products| < G * 144 */
  def groupBits: Int = {
    val maxProd = 12 * 12 // max |S_a * S_b| for e2m1, S in [-12,12]
    var v = group * maxProd + 1
    var w = 1
    while ((1 << w) < v) w += 1
    w
  }
  def groupTermBits: Int = groupBits + 2 * scaleSigBits

  def termBaseBits: Seq[(Int, Int)] = {
    if (group > 1) Seq((groupTermBits, groupBase), (cBits, cBase))
    else Seq((productBits, productBase), (cBits, cBase))
  }
  /** width of a term after applying its constant base shift */
  def magBits: Int = math.max(1, termBaseBits.map { case (n, b) => n + b }.max)
  def alignedBits: Int = magBits
  def sumBits: Int = magBits + log2ceil(nTerms)
  /** signed accumulator width; one extra bit keeps |S| < 2^(width-1) */
  def accBits: Int = sumBits + 1

  /** wide enough for e8m0 scale sums and FP32 accumulator exponents */
  def expBits: Int = 12
  def log2ceil(x: Int): Int = {
    var w = 0
    while ((1 << w) < x) w += 1
    w
  }


  /** output container width */
  def dWidth: Int = dFmt.pw
}


object Presets {
  import Fmts._

  private def t(
      name: String,
      arch: String,
      shape: String,
      k: Int,
      p: Int,
      a: FloatFmt,
      b: FloatFmt,
      c: FloatFmt,
      d: FloatFmt,
      f: Int,
      ez: Int,
      rho: RoundMode
  ): DotConfig =
    DotConfig(name, p, a, b, c, d, f, ez, rho, None, 0, 1, arch, shape, k)

  private def st(
      name: String,
      arch: String,
      shape: String,
      k: Int,
      p: Int,
      a: FloatFmt,
      b: FloatFmt,
      f: Int,
      ez: Int,
      sf: FloatFmt,
      block: Int
  ): DotConfig =
    DotConfig(
      name, p, a, b, f32, f32, f, ez, RZ_FP32,
      Some(sf), block, 1, arch, shape, k
    )

  private def gst(
      name: String,
      arch: String,
      shape: String,
      k: Int,
      p: Int,
      f: Int,
      ez: Int,
      sf: FloatFmt,
      block: Int,
      g: Int
  ): DotConfig =
    DotConfig(
      name, p, e2m1, e2m1, f32, f32, f, ez, RZ_FP32,
      Some(sf), block, g, arch, shape, k
    )

  // -------- Volta (sm_70), HMMA 8x8x4 --------
  val volta_f16_f32 =
    t("volta_f16_f32", "Volta", "m8n8k4.f32.f16.f16.f32", 4, 4, f16, f16, f32, f32, 23, -131, RZ_FP32)
  val volta_f16_f16 =
    t("volta_f16_f16", "Volta", "m8n8k4.f16.f16.f16.f16", 4, 4, f16, f16, f16, f16, 23, -19, RNE_FP16)

  // -------- Turing (sm_75), HMMA 16x8x8 --------
  val turing_f16_f32 =
    t("turing_f16_f32", "Turing", "m16n8k8.f32.f16.f16.f32", 8, 8, f16, f16, f32, f32, 24, -132, RZ_FP32)
  val turing_f16_f16 =
    t("turing_f16_f16", "Turing", "m16n8k8.f16.f16.f16.f16", 8, 8, f16, f16, f16, f16, 24, -20, RNE_FP16)

  // -------- Ampere (sm_80) --------
  val ampere_tf32_f32 =
    t("ampere_tf32_f32", "Ampere", "m16n8k8.f32.tf32.tf32.f32", 8, 4, tf32, tf32, f32, f32, 24, -132, RZ_FP32)
  val ampere_f16_f32 =
    t("ampere_f16_f32", "Ampere", "m16n8k16.f32.f16.f16.f32", 16, 8, f16, f16, f32, f32, 24, -132, RZ_FP32)
  val ampere_f16_f16 =
    t("ampere_f16_f16", "Ampere", "m16n8k16.f16.f16.f16.f16", 16, 8, f16, f16, f16, f16, 24, -20, RNE_FP16)
  val ampere_bf16_f32 =
    t("ampere_bf16_f32", "Ampere", "m16n8k16.f32.bf16.bf16.f32", 16, 8, bf16, bf16, f32, f32, 24, -132, RZ_FP32)

  // -------- Ada Lovelace (sm_89) --------
  val ada_fp8_e4m3_f32 =
    t("ada_fp8_e4m3_f32", "Ada Lovelace", "m16n8k32.f32.e4m3.e4m3.f32", 32, 16, e4m3, e4m3, f32, f32, 13, -132, RZ_E8M13)
  val ada_fp8_e4m3_f16 =
    t("ada_fp8_e4m3_f16", "Ada Lovelace", "m16n8k32.f16.e4m3.e4m3.f16", 32, 16, e4m3, e4m3, f16, f16, 13, -20, RNE_FP16)
  val ada_fp8_e5m2_f32 =
    t("ada_fp8_e5m2_f32", "Ada Lovelace", "m16n8k32.f32.e5m2.e5m2.f32", 32, 16, e5m2, e5m2, f32, f32, 13, -132, RZ_E8M13)
  val ada_fp8_e5m2_f16 =
    t("ada_fp8_e5m2_f16", "Ada Lovelace", "m16n8k32.f16.e5m2.e5m2.f16", 32, 16, e5m2, e5m2, f16, f16, 13, -20, RNE_FP16)

  // -------- Hopper (sm_90) --------
  val hopper_tf32_f32 =
    t("hopper_tf32_f32", "Hopper", "m64n8k8.f32.tf32.tf32", 8, 8, tf32, tf32, f32, f32, 25, -133, RZ_FP32)
  val hopper_f16_f32 =
    t("hopper_f16_f32", "Hopper", "m64n8k16.f32.f16.f16", 16, 16, f16, f16, f32, f32, 25, -133, RZ_FP32)
  val hopper_f16_f16 =
    t("hopper_f16_f16", "Hopper", "m64n8k16.f16.f16.f16", 16, 16, f16, f16, f16, f16, 25, -21, RNE_FP16)
  val hopper_bf16_f32 =
    t("hopper_bf16_f32", "Hopper", "m64n8k16.f32.bf16.bf16", 16, 16, bf16, bf16, f32, f32, 25, -133, RZ_FP32)
  val hopper_fp8_e4m3_f32 =
    t("hopper_fp8_e4m3_f32", "Hopper", "m64n8k32.f32.e4m3.e4m3", 32, 32, e4m3, e4m3, f32, f32, 13, -133, RZ_E8M13)
  val hopper_fp8_e4m3_f16 =
    t("hopper_fp8_e4m3_f16", "Hopper", "m64n8k32.f16.e4m3.e4m3", 32, 32, e4m3, e4m3, f16, f16, 13, -21, RNE_FP16)
  val hopper_fp8_e5m2_f32 =
    t("hopper_fp8_e5m2_f32", "Hopper", "m64n8k32.f32.e5m2.e5m2", 32, 32, e5m2, e5m2, f32, f32, 13, -133, RZ_E8M13)
  val hopper_fp8_e5m2_f16 =
    t("hopper_fp8_e5m2_f16", "Hopper", "m64n8k32.f16.e5m2.e5m2", 32, 32, e5m2, e5m2, f16, f16, 13, -21, RNE_FP16)

  // -------- Blackwell (sm_100) --------
  val blackwell_tf32_f32 =
    t("blackwell_tf32_f32", "Blackwell", "m128n8k8.kind::tf32.f32.tf32.tf32", 8, 8, tf32, tf32, f32, f32, 25, -133, RZ_FP32)
  val blackwell_f16_f32 =
    t("blackwell_f16_f32", "Blackwell", "m128n8k16.kind::f16.f32.f16.f16", 16, 16, f16, f16, f32, f32, 25, -133, RZ_FP32)
  val blackwell_f16_f16 =
    t("blackwell_f16_f16", "Blackwell", "m128n8k16.kind::f16.f16.f16.f16", 16, 16, f16, f16, f16, f16, 25, -21, RNE_FP16)
  val blackwell_bf16_f32 =
    t("blackwell_bf16_f32", "Blackwell", "m128n8k16.kind::f16.f32.bf16.bf16", 16, 16, bf16, bf16, f32, f32, 25, -133, RZ_FP32)
  val blackwell_fp8_e4m3_f32 =
    t("blackwell_fp8_e4m3_f32", "Blackwell", "m128n8k32.kind::f8f6f4.f32.e4m3.e4m3", 32, 32, e4m3, e4m3, f32, f32, 25, -133, RZ_FP32)
  val blackwell_fp8_e4m3_f16 =
    t("blackwell_fp8_e4m3_f16", "Blackwell", "m128n8k32.kind::f8f6f4.f16.e4m3.e4m3", 32, 32, e4m3, e4m3, f16, f16, 25, -21, RNE_FP16)
  val blackwell_fp8_e5m2_f32 =
    t("blackwell_fp8_e5m2_f32", "Blackwell", "m128n8k32.kind::f8f6f4.f32.e5m2.e5m2", 32, 32, e5m2, e5m2, f32, f32, 25, -133, RZ_FP32)
  val blackwell_fp8_e5m2_f16 =
    t("blackwell_fp8_e5m2_f16", "Blackwell", "m128n8k32.kind::f8f6f4.f16.e5m2.e5m2", 32, 32, e5m2, e5m2, f16, f16, 25, -21, RNE_FP16)
  val blackwell_fp6_e3m2_f32 =
    t("blackwell_fp6_e3m2_f32", "Blackwell", "m128n8k32.kind::f8f6f4.f32.e3m2.e3m2", 32, 32, e3m2, e3m2, f32, f32, 25, -133, RZ_FP32)
  val blackwell_fp6_e3m2_f16 =
    t("blackwell_fp6_e3m2_f16", "Blackwell", "m128n8k32.kind::f8f6f4.f16.e3m2.e3m2", 32, 32, e3m2, e3m2, f16, f16, 25, -21, RNE_FP16)
  val blackwell_fp6_e2m3_f32 =
    t("blackwell_fp6_e2m3_f32", "Blackwell", "m128n8k32.kind::f8f6f4.f32.e2m3.e2m3", 32, 32, e2m3, e2m3, f32, f32, 25, -133, RZ_FP32)
  val blackwell_fp6_e2m3_f16 =
    t("blackwell_fp6_e2m3_f16", "Blackwell", "m128n8k32.kind::f8f6f4.f16.e2m3.e2m3", 32, 32, e2m3, e2m3, f16, f16, 25, -21, RNE_FP16)
  val blackwell_fp4_e2m1_f32 =
    t("blackwell_fp4_e2m1_f32", "Blackwell", "m128n8k32.kind::f8f6f4.f32.e2m1.e2m1", 32, 32, e2m1, e2m1, f32, f32, 25, -133, RZ_FP32)
  val blackwell_fp4_e2m1_f16 =
    t("blackwell_fp4_e2m1_f16", "Blackwell", "m128n8k32.kind::f8f6f4.f16.e2m1.e2m1", 32, 32, e2m1, e2m1, f16, f16, 25, -21, RNE_FP16)

  // -------- Blackwell block-scaled (tcgen05 / mma.sync.kind::mxf8f6f4) --------
  val blackwell_mxfp8_e4m3_f32 =
    st("blackwell_mxfp8_e4m3_f32", "Blackwell", "m128n8k32.kind::mxf8f6f4.block32.f32.e4m3.e4m3.ue8m0",
      32, 32, e4m3, e4m3, 25, -133, e8m0, 32)
  val blackwell_mxfp6_e3m2_f32 =
    st("blackwell_mxfp6_e3m2_f32", "Blackwell", "m128n8k32.kind::mxf8f6f4.block32.f32.e3m2.e3m2.ue8m0",
      32, 32, e3m2, e3m2, 25, -133, e8m0, 32)
  val blackwell_mxfp8_e5m2_f32 =
    st("blackwell_mxfp8_e5m2_f32", "Blackwell", "m128n8k32.kind::mxf8f6f4.block32.f32.e5m2.e5m2.ue8m0",
      32, 32, e5m2, e5m2, 25, -133, e8m0, 32)
  val blackwell_mxfp6_e2m3_f32 =
    st("blackwell_mxfp6_e2m3_f32", "Blackwell", "m128n8k32.kind::mxf8f6f4.block32.f32.e2m3.e2m3.ue8m0",
      32, 32, e2m3, e2m3, 25, -133, e8m0, 32)
  val blackwell_mxfp4_e2m1_f32 =
    gst("blackwell_mxfp4_e2m1_f32", "Blackwell", "m128n8k64.kind::mxf4.block32.f32.e2m1.e2m1.ue8m0",
        64, 64, 35, -139, e8m0, 32, 16)
  val blackwell_nvfp4_b16_ue4m3_f32 =
    gst("blackwell_nvfp4_b16_ue4m3_f32", "Blackwell", "m128n8k64.kind::mxf4nvf4.block16.f32.e2m1.e2m1.ue4m3",
        64, 64, 35, -139, ue4m3, 16, 16)
  val blackwell_nvfp4_b16_ue8m0_f32 =
    gst("blackwell_nvfp4_b16_ue8m0_f32", "Blackwell", "m128n8k64.kind::mxf4nvf4.block16.f32.e2m1.e2m1.ue8m0",
        64, 64, 35, -139, e8m0, 16, 16)
  val blackwell_nvfp4_b32_ue8m0_f32 =
    gst("blackwell_nvfp4_b32_ue8m0_f32", "Blackwell", "m128n8k64.kind::mxf4nvf4.block32.f32.e2m1.e2m1.ue8m0",
        64, 64, 35, -139, e8m0, 32, 16)

  val all: Seq[DotConfig] = Seq(
    volta_f16_f32, volta_f16_f16,
    turing_f16_f32, turing_f16_f16,
    ampere_tf32_f32, ampere_f16_f32, ampere_f16_f16, ampere_bf16_f32,
    ada_fp8_e4m3_f32, ada_fp8_e4m3_f16, ada_fp8_e5m2_f32, ada_fp8_e5m2_f16,
    hopper_tf32_f32, hopper_f16_f32, hopper_f16_f16, hopper_bf16_f32,
    hopper_fp8_e4m3_f32, hopper_fp8_e4m3_f16, hopper_fp8_e5m2_f32, hopper_fp8_e5m2_f16,
    blackwell_tf32_f32, blackwell_f16_f32, blackwell_f16_f16, blackwell_bf16_f32,
    blackwell_fp8_e4m3_f32, blackwell_fp8_e4m3_f16, blackwell_fp8_e5m2_f32, blackwell_fp8_e5m2_f16,
    blackwell_fp6_e3m2_f32, blackwell_fp6_e3m2_f16, blackwell_fp6_e2m3_f32, blackwell_fp6_e2m3_f16,
    blackwell_fp4_e2m1_f32, blackwell_fp4_e2m1_f16,
    blackwell_mxfp8_e4m3_f32, blackwell_mxfp8_e5m2_f32,
    blackwell_mxfp6_e3m2_f32, blackwell_mxfp6_e2m3_f32,
    blackwell_mxfp4_e2m1_f32,
    blackwell_nvfp4_b16_ue4m3_f32, blackwell_nvfp4_b16_ue8m0_f32, blackwell_nvfp4_b32_ue8m0_f32
  )
}
