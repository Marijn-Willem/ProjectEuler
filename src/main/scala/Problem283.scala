object Problem283 extends ProblemSolver {
  override protected def getSolution: String = (2*Range(1, 1001).map(getSolutionForT).sum).toString

  private def getSolutionForT(t: Int): Long = {
    val tf = 4*t*t

    var x = 0L
    var y = 0L
    var zn = 0L
    var zd = 0L

    def setVariables(): Unit = {
      x += 1
      y = Math.max(x, Math.ceil((tf.toDouble+1.0)/x.toDouble).toLong)

      zn = tf * (x + y)
      zd = x * y - tf
    }

    def check(): Boolean = zn >= zd * y

    setVariables()
    var sol = 0L

    while (check()) {
      while (check()) {
        if ((zn%zd) == 0)
          sol += x+y+(zn/zd)

        y += 1
        zn += tf
        zd += x
      }

      setVariables()
    }

    sol
  }

  @main def print283(): Unit = print()
}
