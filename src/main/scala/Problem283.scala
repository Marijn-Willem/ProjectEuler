import Util.getPrimes

import scala.annotation.tailrec

object Problem283 extends ProblemSolver {
  private lazy val limit = 1000
  private lazy val primes = getPrimes(Math.sqrt(getEquationFactor(getT(limit), getMaxX(limit)).toDouble).toInt)

  override protected def getSolution: String = (2*Range(1, limit+1).map(getSolutionForN).sum).toString

  private def getSolutionForN(n: Int): Long = {
    val t = getT(n)
    val primesT = getSinglePrimes(t)

    Range(1, getMaxX(n)+1).map(getSolutionForTAndX(t, _, primesT)).sum
  }

  private def getSolutionForTAndX(t: Int, x: Int, primesT: Seq[Int]): Long = {
    val equationFactor = getEquationFactor(t, x)
    val totalFactor = t.toLong*equationFactor.toLong
    val primesEqFac = getSinglePrimes(equationFactor)
    val allPrimes = (primesT ++ primesEqFac).distinct.sortBy(i => -i)

    def solForD(d: Long): Long = {
      val dComp = totalFactor / d
      if ((d+t) % x == 0 && (dComp+t) % x == 0) {
        val y = (d+t)/x
        val z = (dComp+t)/x
        if (y >= x) x+y+z else 0
      }
      else
        0
    }

    def iter(d: Long, pIndX: Int): Long =
      if (pIndX == allPrimes.length)
        solForD(d)
      else {
        var dd = d
        var ps = 0L

        while (totalFactor%dd == 0 && dd <= totalFactor/dd) {
          ps += iter(dd, pIndX+1)
          dd *= allPrimes(pIndX)
        }

        ps
      }

    iter(1, 0)
  }

  private def getSinglePrimes(n: Int): Seq[Int] = {
    @tailrec
    def f(m: Int, pIndX: Int, sq: Seq[Int]): Seq[Int] = {
      if (pIndX < primes.length) {
        val prime = primes(pIndX)

        if (prime * prime > m)
          sq ++ Seq(m).filter(_ > 1)
        else if (m % prime > 0)
          f(m, pIndX + 1, sq)
        else {
          var mm = m

          while (mm % prime == 0)
            mm /= prime

          f(mm, pIndX + 1, sq ++ Seq(prime))
        }
      }
      else
        sq ++ Seq(m).filter(_ > 1)
    }

    f(n, 0, Seq.empty)
  }

  private def getT(n: Int): Int = 4*n*n

  private def getMaxX(n: Int): Int = (Math.sqrt(3) * 2 * n).toInt

  private def getEquationFactor(t: Int, x: Int): Int = x*x+t

  @main def print283(): Unit = print()
}
