/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.numberapps

import com.phasmidsoftware.number.algebra.eager.{Angle, WholeNumber}
import com.phasmidsoftware.number.algebra.util.LatexRenderer.LatexRendererOps
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.expression.expr.*
import com.phasmidsoftware.number.expression.expr.Root.{phi, rootTwo}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Success

class NumberAppsSpec extends AnyFlatSpec with Matchers {

  behavior of "getExpressions"

  private val (expr0, expr1, expr2, expr3, expr4, expr5, expr6, expr7, expr8) = getExpressions

  it should "build expr0 (∅ + 1 + 2 * 3) as a lazy 7" in {
    expr0 shouldBe a[BiFunction]
    expr0.materialize shouldBe WholeNumber(7)
    expr0.toLatex shouldBe "7"
  }
  it should "build expr1 (∅ * 1 * 2 * 3) as a lazy 6" in {
    expr1 shouldBe a[BiFunction]
    expr1.materialize shouldBe WholeNumber(6)
    expr1.toLatex shouldBe "6"
  }
  it should "build expr2 (math interpolator) as an eager 7" in {
    expr2 shouldBe WholeNumber(7)
    expr2.toLatex shouldBe "7"
  }
  it should "build expr3 (lazymath interpolator) as a simplified 49" in {
    expr3 shouldBe a[Literal]
    expr3.materialize shouldBe WholeNumber(49)
    expr3.toLatex shouldBe "49"
  }
  it should "build expr4 (puremath interpolator) as a lazy 7" in {
    expr4 shouldBe a[BiFunction]
    expr4.materialize shouldBe WholeNumber(7)
    expr4.toLatex shouldBe "7"
  }
  it should "build expr5 (one + 2 * 3) as a lazy 7" in {
    expr5 shouldBe a[BiFunction]
    expr5.materialize shouldBe WholeNumber(7)
    expr5.toLatex shouldBe "7"
  }
  it should "build expr6 (π / 2) as a lazy ½𝛑" in {
    expr6 shouldBe a[BiFunction]
    expr6.materialize shouldBe Angle(Rational.half)
    expr6.toLatex shouldBe "½𝛑"
  }
  it should "build expr7 (sin(π / 2)) as a lazy 1" in {
    expr7 shouldBe a[UniFunction]
    expr7.materialize shouldBe WholeNumber(1)
    expr7.toLatex shouldBe "1"
  }
  it should "build expr8 (1 + 2 as Expression) as 3" in {
    expr8.materialize shouldBe WholeNumber(3)
    expr8.toLatex shouldBe "3"
  }

  behavior of "Basel Problem"

  it should "approximate π via the Basel problem" in {
    baselProblem() match {
      case Success(pi) =>
        pi.render shouldBe "3.140637100985938±0.03%"
        pi.toNominalDouble.get shouldBe math.Pi +- 0.01
      case other => fail(s"Basel series did not converge: $other")
    }
  }

  behavior of "exampleMainProgram demonstrations"

  it should "render the predefined constants" in {
    Seq(Zero, One, Pi, E, phi, rootTwo, I, Infinity).map(_.render) shouldBe
      List("0", "1", "𝛑", "e", "𝛗", "√2", "i", "∞")
  }
  it should "demonstrate Euler's identity" in {
    val negOne = E ∧ (I * Pi)
    negOne.render shouldBe "-1"
    negOne.materialize shouldBe WholeNumber(-1)
  }
  // Currently renders as "{* i 𝛑 ½}". Reported as pending until the rendering is fixed,
  // after which pendingUntilFixed fails, as a reminder to remove it.
  it should "compute ln(i)" in pendingUntilFixed {
    I.ln.render shouldBe "½i𝛑"
  }
  it should "evaluate exp(ln(2)) as 2" in {
    L2.render shouldBe "ln(2)"
    L2.function(Exp).evaluateAsIs.map(_.render) shouldBe Some("2")
  }
}
