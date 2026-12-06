// 28038042515673772
object Problem283 extends ProblemSolver {
  override protected def getSolution: String = (2*Range(1, 1001).map(getSolutionForT).sum).toString

  private def getSolutionForT(t: Int): Long = {
    val tf = 4*t*t

    var x = 0L
    var y = 0L
    var zn = 0L
    var zd = 0L

    def setVariables(xx: Long, yy: Long): Unit = {
      x = xx
      y = yy

      zn = tf * (x + y)
      zd = x * y - tf
      while (zd <= 0) {
        y += 1
        zn += tf
        zd += x
      }
    }

    def check(): Boolean = zn >= zd * y

    setVariables(1, 2)
    var sol = 0L

    while (check()) {
      while (check()) {
        if ((zn%zd) == 0)
          sol += x+y+(zn/zd)

        setVariables(x, y+1)
      }

      setVariables(x+1, x+2)
    }

    sol
  }

  @main def print283(): Unit = print()
}
