import scala.annotation.tailrec
import scala.collection.mutable.ArrayBuffer

object Util {
  type Fractional = (Long, Long)

  def getPrimes(n: Int): Seq[Int] = {
    val sieveArr = Array.fill(n+1)(true)
    sieveArr(0) = false
    sieveArr(1) = false

    val maxI = Math.sqrt(n)

    var i = 2
    var j = 0

    while (i <= maxI) {
      if (sieveArr(i)) {
        j = i*i

        while (j <= n) {
          sieveArr(j) = false
          j += i
        }
      }

      i += 1
    }

    sieveArr.indices.filter(sieveArr)
  }

  def getDivisors(n: Long, primes: Seq[Int]): Seq[Int] = {
    var divisors = Seq(1)
    val maxP = Math.sqrt(n.toDouble).toInt
    
    var m = n
    var pIndX = 0
    
    while (m > 1 && pIndX < primes.length && primes(pIndX) <= maxP) {
      val prime = primes(pIndX)
      
      while (m % prime == 0) {
        divisors = (divisors ++ divisors.map(_ * prime)).distinct
        m /= prime
      }
      
      pIndX += 1
    }

    if (m > 1)
      divisors = divisors ++ divisors.map(_ * m.toInt)
    
    divisors.sorted
  }

  def add(x: Fractional, y: Fractional): Fractional = {
    val num = (x._1*y._2) + (x._2*y._1)
    val den = x._2*y._2

    val gc = if (num == 0) den else gcd(num, den)

    (num/gc, den/gc)
  }

  def modExPow(b: Int, e: Int, m: Int): Int = {
    var ee = e
    var bb = b
    var res = 1

    while (ee > 0) {
      if ((ee % 2) == 1)
        res = productModulo(bb, res, m)

      bb = productModulo(bb, bb, m)
      ee >>= 1
    }

    res
  }

  def sumMod(x: Int, y: Int, m: Int): Int = ((x.toLong + y.toLong) % m).toInt
  
  def diffMod(x: Int, y: Int, m: Int): Int = ((x.toLong + m.toLong - y.toLong) % m).toInt

  def getTotient(n: Int, primes: Seq[Int]): Int = {
    val maxPrime = Math.sqrt(n)

    var totient = 1
    var m = n
    var indX = 0

    while (m > 1 && indX < primes.length && primes(indX) <= maxPrime) {
      val prime = primes(indX)

      if ((m % prime) == 0) {
        totient *= prime-1
        m /= prime
      }

      while ((m % prime) == 0) {
        totient *= prime
        m /= prime
      }

      indX += 1
    }

    if (m > 1)
      totient *= m-1

    totient
  }

  @tailrec
  private def gcd(x: Long, y: Long): Long = {
    val xAbs = Math.abs(x)
    val yAbs = Math.abs(y)

    val mn = Math.min(xAbs, yAbs)
    val mx = Math.max(xAbs, yAbs)
    val md = mx % mn

    if (md == 0) mn else gcd(md, mn)
  }

  private def productModulo(x: Int, y: Int, m: Int): Int = ((x.toLong * y.toLong) % m).toInt
}
