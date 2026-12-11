/*
 * Copyright (c) 2026. Phasmid Software
 */
package com.phasmidsoftware.numberapps

import com.phasmidsoftware.number.algebra.eager.Eager
import com.phasmidsoftware.number.algebra.util.LatexRenderer.LatexRendererOps
import com.phasmidsoftware.number.core.inner.Rational
import com.phasmidsoftware.number.core.numerical.{InfiniteSeries, Number}
import com.phasmidsoftware.number.core.numerical.Number.rationalToNumber
import com.phasmidsoftware.number.expression.expr.Root.{phi, rootTwo}
import com.phasmidsoftware.number.expression.expr.*
import com.phasmidsoftware.number.expression.expr.ExpressionPrelude.{one, π}
import scala.util.{Success, Failure}

@main def exampleMainProgram(): Unit =

  val (expr0: Expression, expr1: Expression, expr2: Eager, expr3: Expression, expr4: Expression, expr5: Expression, expr6: Expression, expr7: Expression, expr8: Expression) = 
    getExpressions

  // Print the LaTeX form of each example (all are Expressions except expr2, which is Eager)
  println(expr0.toLatex)
  println(expr1.toLatex)
  println(expr2.toLatex)
  println(expr3.toLatex)
  println(expr4.toLatex)
  println(expr5.toLatex)
  println(expr6.toLatex)
  println(expr7.toLatex)
  println(expr8.toLatex)

  println("Hello, NumberApps!")

  /**
    * This should output the following: List(0, 1, 𝛑, e, 𝛗, √2, i, ∞)
    */
  val constants: Seq[String] = {
    Seq(Zero, One, Pi, E, phi, rootTwo, I, Infinity).map(_.render)
  }
  println(constants)

  /**
    * This demonstrates Euler's identity.
    * [[https://en.wikipedia.org/wiki/Euler%27s_identity]]
    * The output should be -1.
    */
  val negOne = E ∧ (I * Pi)
  println(negOne.render)

  /**
    * This demonstrates the "Basel" problem, another famous problem solved first by Euler.
    * [[https://en.wikipedia.org/wiki/Basel_problem]]
    * After showing the first ten terms of the series, it should output the following: 3.140637100985938±0.03%
    */
  baselProblem(true) match {
    case Success(pi) => println(pi.render)
    case Failure(e) => println(s"Basel Problem failed: $e")
  }

  /**
    * The following computes ln(i), which should print as ½i𝛑.
    */
  val x = I.ln
  println(x.render)

  /**
    * This should first print "ln(2)" followed by "2"
    */
  val y = L2
  println(y.render)
  val z: Transcendental = y.function(Exp)
  z.evaluateAsIs match {
    case Some(a) => println(a.render)
    case None =>
  }

def getExpressions = {
  import com.phasmidsoftware.number.top.expr.*

  // Method 1: Start with identity operator
  val expr0 = ∅ + 1 + 2 * 3 // lazy 7
  val expr1 = ∅ * 1 * 2 * 3 // lazy 6

  // Method 2: String interpolators
  val expr2 = math"1 + 2 * 3" // resulting type is eager 7
  val expr3 = lazymath"$expr1∧2 + 3 * $expr1 - 5" // resulting type is a simplified Expression with (lazy) value 49
  val expr4 = puremath"1 + 2 * 3" // resulting type is lazy 7

  // Method 3: Predefined constants
  val expr5 = one + 2 * 3 // lazy 7
  val expr6 = π / 2 // lazy ½𝛑
  val expr7 = sin(expr6) // lazy 1

  // Method 4: Explicit type annotation
  val expr8: Expression = 1 + 2 // lazy 3
  (expr0, expr1, expr2, expr3, expr4, expr5, expr6, expr7, expr8)
}

/**
  * Approximates Pi using the Basel problem identity, where the sum of the reciprocal squares
  * is equal to Pi squared divided by 6.
  *
  * The method constructs the infinite p-series with exponent 2, evaluates it to a fixed
  * tolerance, multiplies the resulting sum by 6, and returns its square root as an
  * approximation of Pi.
  *
  * NOTE that it converges slowly so it's probably not a good idea to reduce the tolerance much more.
  *
  * @param printSeries true to print a rendered preview of the first terms of the series; false otherwise
  * @return the evaluated approximation of Pi, or a failure if the series evaluation cannot be completed
  */
def baselProblem(printSeries: Boolean = false) = {
  import com.phasmidsoftware.number.core.numerical.Convergence.PSeries

  val basel: InfiniteSeries[Number] = InfiniteSeries(LazyList.from(1).map(x => Rational(x).invert.square), PSeries(2))
  if (printSeries) println(basel.render(10))
  basel.evaluateToTolerance(1E-6).map(x => (6 * x).sqrt)
}