import Util.{getDivisors, getPrimes}

object Problem283 extends ProblemSolver {
  private lazy val ratioLimit = 4000000
  private lazy val primes = getPrimes(ratioLimit)

  override protected def getSolution: String = Range(1, 1001).map(t => getSolutionFor(4*t*t)).sum.toString

  private def getSolutionFor(t: Int): Long = {
    val divsT = getDivisors(t, primes)
    var maxZ = t.toLong
    var z = 1

    var sp = 0L

    while (z <= maxZ) {
      val g = divsT.takeWhile(_ <= z).filter(d => (z%d) == 0).last
      val d = (z / g) * (z / g)
      val k = (z / g) * (t / g)
      val modD = (d-(k%d))%d
      val xy = k.toLong * (k + z * d).toLong
      val divMax = Math.sqrt(xy.toDouble).toLong
      val divsZ = getDivisors(z / g, primes)
      val divsF2 = getDivisors(k + z * d, primes)

      val divsAgg = (for {
        dT <- divsT if ((t/g)%dT) == 0
        dZ <- divsZ
        dF2 <- divsF2
        da = dT.toLong * dZ.toLong * dF2.toLong if da <= divMax && (da%d) == modD && ((xy/da)%d) == modD
      } yield da).distinct

      divsAgg.foreach(dv => {
        val x = dv + k
        val y = (xy / dv) + k

        if (x > d*z && y > d*z) {
          sp += (x/d) + (y/d) + z
          maxZ = Math.min(maxZ, y/d)
        }
      })

      z += 1
    }

    sp
  }

  @main def print283(): Unit = print()
}
