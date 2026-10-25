import scala.collection.mutable.ArrayBuffer
import Util.{sumMod, diffMod, modExPow}

object Problem282 extends ProblemSolver {
  private lazy val md = Math.pow(14, 8).toInt
  private lazy val orbits = {
    val orbits = ArrayBuffer.empty[Int]
    var next = getOrbit(md)

    while (next > 2) {
      orbits.append(next)
      next = getOrbit(next)
    }

    orbits
  }

  override protected def getSolution: String = {
    val res4 = getResultForTower(3)
    val resGt4 = getResultForTower(orbits.length)

    s"${Seq(1, 3, 7, 61, res4, resGt4, resGt4).foldLeft(0){ case (acc, x) => sumMod(acc, x, md) } }"
  }

  private def getResultForTower(tower: Int): Int = {
    val orbitsTower = orbits.take(tower)

    val resExp = orbitsTower.reverse.foldLeft(16+orbitsTower.last){ case (res, m) => modExPow(2, res, m)+m }
    diffMod(modExPow(2, resExp, md), 3, md)
  }

  private def getOrbit(n: Int): Int = {
    var m = n

    while ((m%2) == 0)
      m /= 2

    if (m > 1) {
      var b = 2
      var c = 1

      while (b != 1) {
        b = (2 * b) % m
        c += 1
      }

      c
    }
    else
      0
  }

  @main def print282(): Unit = print()
}
