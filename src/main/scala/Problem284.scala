import scala.collection.mutable.ArrayBuffer

object Problem284 extends ProblemSolver {
  private lazy val base = 14
  private lazy val maxN = 10000
  private lazy val digitArr = {
    val ab = ArrayBuffer.empty[Int]
    val bh = base/2

    ab.append(bh)
    ab.append((bh*bh)/base)

    ab
  }
  private lazy val carryArr = ArrayBuffer.empty[Int]

  override protected def getSolution: String = {
    Range(0, maxN-2).foreach(_ => addDigit())
    toArray(digitSum()).reverse.map(nToChar).mkString
  }

  private def addDigit(): Unit = {
    val arr = sumWithCarries(toArray(nextDigitAsLong()))

    digitArr.append(arr.head)
    carryArr.clear()
    carryArr.addAll(arr.tail)
  }

  private def nextDigitAsLong(): Long = {
    var nextDigit = digitArr.last.toLong

    Range(1, (digitArr.length+1)/2).foreach(i => {
      nextDigit += 2*digitArr(i)*digitArr(digitArr.length-i)
    })

    if ((digitArr.length%2)==0)
      nextDigit += digitArr(digitArr.length/2)*digitArr(digitArr.length/2)

    nextDigit
  }

  private def toArray(l: Long): ArrayBuffer[Int] = {
    val ab = ArrayBuffer.empty[Int]
    var ll = l

    while (ll > 0) {
      ab.append((ll%base).toInt)
      ll /= base
    }

    ab
  }

  private def sumWithCarries(ab: ArrayBuffer[Int]): ArrayBuffer[Int] = {
    val abRes = ArrayBuffer.empty[Int]
    val maxLength = maxN-digitArr.length
    var carry = 0

    if (carryArr.length > maxLength)
      carryArr.remove(maxLength, carryArr.length-maxLength)

    if (ab.length > maxLength)
      ab.remove(maxLength, ab.length-maxLength)

    if (ab.length < carryArr.length)
      Range(0, carryArr.length-ab.length).foreach(_ => ab.append(0))
    else if (ab.length > carryArr.length)
      Range(0, ab.length-carryArr.length).foreach(_ => carryArr.append(0))

    carryArr.lazyZip(ab).foreach((x, y) => {
      val s = carry+x+y
      abRes.append(s%base)
      carry = s/base
    })

    if (carry > 0 && abRes.length < maxLength)
      abRes.append(carry)

    abRes
  }

  private def digitSum(): Long = {
    var digitSumLo = (base/2).toLong
    var digitSumHi = digitSumLo + 1

    var digitSumUniqueLo = digitSumLo
    var digitSumUniqueHi = digitSumHi

    digitArr.tail.foreach(d => {
      if (d > 0) {
        digitSumUniqueLo += d
        digitSumLo += digitSumUniqueLo
      }

      if (d < base-1) {
        digitSumUniqueHi += base-1-d
        digitSumHi += digitSumUniqueHi
      }
    })

    digitSumLo+digitSumHi+1
  }

  private def nToChar(n: Int): Char = n match {
    case 10 => 'a'
    case 11 => 'b'
    case 12 => 'c'
    case 13 => 'd'
    case _ => n.toString.head
  }

  @main def print284(): Unit = print()
}
