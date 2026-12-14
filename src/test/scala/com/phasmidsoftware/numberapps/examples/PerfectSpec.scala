/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.numberapps.examples

import com.phasmidsoftware.number.core.inner.Prime
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PerfectSpec extends AnyFlatSpec with Matchers {

  behavior of "perfect"

  private val perfect2 = Perfect(Prime(2))
  private val perfect3 = Perfect(Prime(3))
  private val perfect5 = Perfect(Prime(5))
  private val perfect7 = Perfect(Prime(7))
  private val perfect11 = Perfect(Prime(11))
  private val perfect13 = Perfect(Prime(13))


  it should "build first 5 perfect numbers" in {
    println(perfect2)
    println(perfect3)
    println(perfect5)
    println(perfect7)
    println(perfect11)
    println(perfect13)

    perfect2.isValid shouldBe true
    perfect3.isValid shouldBe true
    perfect5.isValid shouldBe true
    perfect7.isValid shouldBe true
    perfect11.isValid shouldBe false
    perfect13.isValid shouldBe true
  }
}
