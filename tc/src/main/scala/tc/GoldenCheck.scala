package tc

/** Check the Golden model against MMA-Sim vectors. */
object GoldenCheck {
  def main(args: Array[String]): Unit = {
    val dir = if (args.nonEmpty) args(0) else "vectors"
    var total = 0L
    var bad = 0L
    for (cfg <- Presets.all) {
      val cases = Vectors.load(cfg, dir)
      var n = 0L
      var b = 0L
      for ((cse, idx) <- cases.zipWithIndex) {
        val a = Vectors.unpack(cse.a, cfg.aFmt.pw, cfg.p)
        val bb = Vectors.unpack(cse.b, cfg.bFmt.pw, cfg.p)
        val d = Golden.eval(cfg, a, bb, cse.c, cse.alpha, cse.beta)
        n += 1
        if (d != cse.d) {
          b += 1
          if (b <= 3) {
            println(s"MISMATCH ${cfg.name} case $idx:")
            println(s"  a=${a.map(_.toString(16)).mkString(",")}")
            println(s"  b=${bb.map(_.toString(16)).mkString(",")}")
            println(s"  c=${cse.c.toString(16)} alpha=${cse.alpha.map(_.toString(16)).mkString(",")} beta=${cse.beta.map(_.toString(16)).mkString(",")}")
            println(s"  got=${d.toString(16)} exp=${cse.d.toString(16)}")
          }
        }
      }
      println(f"${cfg.name}%-24s cases=$n%6d mismatch=$b")
      total += n
      bad += b
    }
    println(s"TOTAL cases=$total mismatch=$bad")
    if (bad > 0) sys.exit(1)
  }
}
