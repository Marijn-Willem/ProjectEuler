import scala.collection.mutable.ArrayBuffer
import Util.{getPrimes, sumMod, diffMod, modExPow, getTotient}

object Problem282 extends ProblemSolver {
  private lazy val md = Math.pow(14, 8).toInt
  private lazy val mdTot = 6*Math.pow(7, 7).toInt
  private lazy val primes = getPrimes(Math.sqrt(mdTot).toInt)
  private lazy val orbits = {
    val orbits = ArrayBuffer.empty[Int]
    orbits.append(md)
    var next = mdTot

    while (next > 2) {
      orbits.append(next)
      next = getOrbit(next)
    }

    orbits
  }

  override protected def getSolution: String = {
    val res4 = getResultForTower(4)
    val resGt4 = getResultForTower(orbits.length)

    s"${Seq(1, 3, 7, 61, res4, resGt4, resGt4).foldLeft(0){ case (acc, x) => sumMod(acc, x, md) }}"
  }

  private def getResultForTower(tower: Int): Int = {
    val orbitsTower = orbits.take(tower)

    val resExp = orbitsTower.reverse.foldLeft(16){ case (res, m) => modExPow(2, res, m) }
    diffMod(resExp, 3, md)
  }

  private def getOrbit(n: Int): Int = {
    var m = n

    while ((m%2) == 0)
      m /= 2

    getTotient(m, primes)
  }

  @main def print282(): Unit = print()
}
