package tc

import java.io.File
import circt.stage.ChiselStage

/** Emit the combinational SystemVerilog for every preset and refresh the manifest. */
object Generate {
  def main(args: Array[String]): Unit = {
    val out = if (args.nonEmpty) args(0) else "generated"
    new File(out).mkdirs()
    Manifest.main(Array(out))
    val only = sys.env.get("TC_CONFIGS").map(_.split(",").toSet)
    for (cfg <- Presets.all if only.forall(_.contains(cfg.name))) {
      val dir = s"$out/sv/${cfg.name}"
      new File(dir).mkdirs()
      ChiselStage.emitSystemVerilogFile(
        new DotUnit(cfg),
        Array("--target-dir", dir),
        Array("--disable-all-randomization", "--strip-debug-info")
      )
      println(s"emitted $dir")
    }
  }
}
