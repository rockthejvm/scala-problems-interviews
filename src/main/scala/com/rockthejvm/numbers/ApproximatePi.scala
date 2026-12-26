package com.rockthejvm.numbers

import scala.util.Random

object ApproximatePi {

  val random = new Random(System.currentTimeMillis())

  // compute Pi using Monte-Carlo
  def approximatePi(nPoints: Int): Double = {

    val nPointsInsideCircle = (1 to nPoints).map { _ =>
      val x = random.nextDouble()
      val y = random.nextDouble()

      x * x + y * y
    }.count(distance => distance < 1)

    nPointsInsideCircle * 4.0 / nPoints // approximation of PI
  }

  def main(args: Array[String]): Unit = {
    println(s"Reference: ${Math.PI}")
    println(approximatePi(1000))
    println(approximatePi(10000))
    println(approximatePi(100000))
    println(approximatePi(1000000))
    println(approximatePi(10000000))
    println(approximatePi(100000000))
  }
}
