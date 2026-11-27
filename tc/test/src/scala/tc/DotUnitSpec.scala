package tc

import chisel3._
import chisel3.simulator.EphemeralSimulator._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DotUnitSpec extends AnyFlatSpec with Matchers {
  private val vecDir = sys.env.getOrElse("TC_VECDIR", "vectors")
  private val only = sys.env.get("TC_CONFIGS").map(_.split(",").toSet)
  private val maxCases = sys.env.get("TC_CASES").map(_.toInt).getOrElse(100000)

  private def cfgList = Presets.all.filter(c => only.forall(_.contains(c.name)))


  it should "flush an extremely small RNE result to zero" in {
    // F=23 with a very low eZero makes the subnormal right shift (47) larger
    // than accBits (29); the RNE shifter must saturate to zero, not round up.
    val cfg = DotConfig(
      "rne_sat", 4, Fmts.f16, Fmts.f16, Fmts.f16, Fmts.f16,
      23, -100, RNE_FP16, None, 0, 1, "test", "test", 4
    )
    val a = BigInt("0001000100010001", 16)
    val expected = Golden.eval(cfg, Seq.fill(4)(BigInt(1)), Seq.fill(4)(BigInt(1)), BigInt(0))
    simulate(new DotUnit(cfg)) { dut =>
      dut.io.a.poke(a.U(dut.io.a.getWidth.W))
      dut.io.b.poke(a.U(dut.io.b.getWidth.W))
      dut.io.c.poke(0.U(dut.io.c.getWidth.W))
      dut.io.alpha.poke(0.U)
      dut.io.beta.poke(0.U)
      dut.io.d.peek().litValue shouldBe expected
    }
  }

  for (cfg <- cfgList) {
    it should s"be bit-exact with MMA-Sim: ${cfg.name}" in {
      val cases = Vectors.load(cfg, vecDir).take(maxCases)
      if (cases.isEmpty) {
        cancel(s"no vectors for ${cfg.name}")
      }
      var bad = 0L
      simulate(new DotUnit(cfg)) { dut =>
        for ((cse, idx) <- cases.zipWithIndex) {
          dut.io.a.poke(cse.a.U(dut.io.a.getWidth.W))
          dut.io.b.poke(cse.b.U(dut.io.b.getWidth.W))
          dut.io.c.poke(cse.c.U(dut.io.c.getWidth.W))
          val alpha = if (cfg.nBlocks > 0) cse.alpha else Seq(BigInt(0))
          val beta = if (cfg.nBlocks > 0) cse.beta else Seq(BigInt(0))
          dut.io.alpha.poke(packLanes(alpha, cfg.scaleFmt.map(_.pw).getOrElse(1)).U(dut.io.alpha.getWidth.W))
          dut.io.beta.poke(packLanes(beta, cfg.scaleFmt.map(_.pw).getOrElse(1)).U(dut.io.beta.getWidth.W))
          val got = dut.io.d.peek().litValue
          if (got != cse.d) {
            bad += 1
            if (bad <= 5) {
              info(s"MISMATCH ${cfg.name} case $idx: got=0x${got.toString(16)} exp=0x${cse.d.toString(16)}")
              info(s"  a=${cse.a.toString(16)} b=${cse.b.toString(16)} c=${cse.c.toString(16)}")
              if (cfg.nBlocks > 0) info(s"  alpha=${cse.alpha.map(_.toString(16))} beta=${cse.beta.map(_.toString(16))}")
            }
          }
        }
      }
      withClue(s"${cfg.name}: ") { bad shouldBe 0L }
    }
  }

  private def packLanes(v: Seq[BigInt], w: Int): BigInt =
    v.zipWithIndex.map { case (x, i) => x << (i * w) }.foldLeft(BigInt(0))(_ | _)
}
