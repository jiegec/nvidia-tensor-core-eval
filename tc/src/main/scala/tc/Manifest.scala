package tc

import java.io.{File, PrintWriter}

/** Emits the machine-readable description of every preset.  This file is the
  * single source of truth consumed by the Python vector generator and by the
  * synthesis sweep.
  */
object Manifest {
  def json(cfg: DotConfig): String = {
    val mode =
      if (cfg.group > 1) "GST"
      else if (cfg.scaleFmt.isDefined) "ST"
      else "T"
    val scale = cfg.scaleFmt.map(_.name).getOrElse("none")
    def q(s: String) = "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
    s"""    {
       |      "name": ${q(cfg.name)},
       |      "mode": ${q(mode)},
       |      "p": ${cfg.p},
       |      "a": ${q(cfg.aFmt.name)}, "b": ${q(cfg.bFmt.name)},
       |      "c": ${q(cfg.cFmt.name)}, "d": ${q(cfg.dFmt.name)},
       |      "F": ${cfg.fBits}, "rho": ${q(cfg.rho.name)}, "eZero": ${cfg.eZero},
       |      "scale": ${q(scale)}, "block": ${cfg.blockSize}, "group": ${cfg.group},
       |      "arch": ${q(cfg.arch)}, "shape": ${q(cfg.shape)}, "k": ${cfg.k},
       |      "nBlocks": ${cfg.nBlocks}, "nTerms": ${cfg.nTerms},
       |      "aW": ${cfg.aFmt.pw}, "bW": ${cfg.bFmt.pw}, "cW": ${cfg.cFmt.pw},
       |      "dW": ${cfg.dWidth}, "sW": ${cfg.scaleFmt.map(_.pw).getOrElse(0)},
       |      "alignedBits": ${cfg.alignedBits}, "sumBits": ${cfg.sumBits},
       |      "accBits": ${cfg.accBits}
       |    }""".stripMargin
  }

  def main(args: Array[String]): Unit = {
    val dir = new File(if (args.nonEmpty) args(0) else "generated")
    dir.mkdirs()
    val f = new File(dir, "configs.json")
    val w = new PrintWriter(f)
    w.println("{")
    w.println("  \"generator\": \"mill tc.runMain tc.Manifest\",")
    w.println("  \"configs\": [")
    w.println(Presets.all.map(json).mkString(",\n"))
    w.println("  ]")
    w.println("}")
    w.close()
    println(s"wrote ${f.getPath} (${Presets.all.size} configs)")
  }
}
