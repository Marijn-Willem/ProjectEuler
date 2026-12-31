import Util.getTriangleArea

import scala.annotation.tailrec

object Problem285 extends ProblemSolver {
  private lazy val limit = 100000

  override protected def getSolution: String = iter(1, 0, 0).toString

  @tailrec
  private def iter(k: Int, prevArea: Double, acc: Double): Double =
    if (k <= limit) {
      val area = getAreaForR(k+0.5)
      val accNew = acc+((area-prevArea)/k)

      iter(k+1, area, accNew)
    }
    else
      acc

  private def getAreaForR(r: Double): Double = {
    val r2 = r * r
    val quarterCircle = Math.PI * r2 / 4
    val phi = Math.asin(1 / r)
    val circleSection = (1 - (4 * phi / Math.PI)) * quarterCircle

    val cordX = Math.sqrt(r2 - 1)
    val lineInSection = Math.sqrt(2) * (cordX - 1)
    val triangleInSection = getTriangleArea(r, r, lineInSection)
    val triangleInKSpace = (cordX - 1) * (cordX - 1) / 2

    circleSection - triangleInSection + triangleInKSpace
  }

  @main def print285(): Unit = print()
}
