package tc

import java.io.File
import scala.io.Source

object Vectors {
  final case class Case(
      a: BigInt,
      b: BigInt,
      c: BigInt,
      alpha: Seq[BigInt],
      beta: Seq[BigInt],
      d: BigInt
  )

  def unpack(v: BigInt, w: Int, n: Int): Seq[BigInt] =
    (0 until n).map(i => (v >> (i * w)) & ((BigInt(1) << w) - 1))

  def load(cfg: DotConfig, dir: String): Seq[Case] = {
    val f = new File(dir, cfg.name + ".vec")
    if (!f.exists()) return Seq.empty
    val nb = cfg.nBlocks
    for (line <- Source.fromFile(f).getLines().toSeq
         if !line.trim.startsWith("#") && line.trim.nonEmpty) yield {
      val p = line.trim.split("\\s+")
      val a = BigInt(p(0), 16)
      val b = BigInt(p(1), 16)
      val c = BigInt(p(2), 16)
      if (nb > 0) {
        Case(a, b, c,
          unpack(BigInt(p(3), 16), cfg.scaleFmt.get.pw, nb),
          unpack(BigInt(p(4), 16), cfg.scaleFmt.get.pw, nb),
          BigInt(p(5), 16))
      } else Case(a, b, c, Nil, Nil, BigInt(p(3), 16))
    }
  }
}
