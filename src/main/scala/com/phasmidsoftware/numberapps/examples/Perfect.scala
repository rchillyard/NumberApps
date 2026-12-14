package com.phasmidsoftware.numberapps.examples

import com.phasmidsoftware.number.core.inner.Prime

case class Perfect(p: Prime) {
  require(p.n < Integer.MAX_VALUE, s"Invalid prime $p (${p.n} must be less than ${Integer.MAX_VALUE}")
  private lazy val m: BigInt = Prime.mersenneNumber(p)
  private lazy val mIsProbablePrime: Boolean = Prime(m).isProbablePrime
  private lazy val n: BigInt = BigInt(2).pow(p.n.toInt - 1) * m
  private lazy val divisors: Seq[BigInt] = (1 until n.toInt).map(BigInt(_)).filter(x => n % x == 0)
  private val sumOfDivisors: BigInt = divisors.sum
  lazy val isValid: Boolean = mIsProbablePrime && n == sumOfDivisors

  override def toString: String = s"Perfect($p): m = $m; mIsProbablePrime = $mIsProbablePrime;  n = $n; sumOfDivisors = $sumOfDivisors; divisors = ${divisors.mkString(", ")}"
}

object Perfect {
  def apply(n: Int): Perfect = Perfect(Prime(n))
}