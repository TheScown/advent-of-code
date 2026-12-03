package space.scown.adventofcode
package advent2026

import lib.{Complex, Files, Grid, Problem}

case class Day3(input: Vector[String]) extends Problem {
  override def solve1(): Unit = {
    val grid = Grid(input.map(line => line.toVector.map(_ == '#'))).zipWithIndex

    val topLefts = grid.filter(_._1).map(_._2)

    val result = topLefts.map { address =>
      val restOfRow = grid.row(address.im).filter {
        case (on, a) => on && a.re > address.re
      }.map(_._2)

      restOfRow.count { a =>
        val sideLength = a.re - address.re
        val bottomLeft = address - Complex(0, sideLength)
        val bottomRight = a - Complex(0, sideLength)

        grid.getOrElse(bottomLeft, (false, bottomLeft))._1 && grid.getOrElse(bottomRight, (false, bottomRight))._1
      }
    }.sum

    println(s"Result 1: $result")
  }

  override def solve2(): Unit = {
    val grid = Grid(input.map(line => line.toVector.map(_ == '#'))).zipWithIndex

    val topLefts = grid.filter(_._1).map(_._2)

    val result = topLefts.map { address =>
      val downAndRight = grid.filter {
        case (on, a) => on && a.re > address.re && a.im <= address.im
      }.map(_._2)

      downAndRight.count { a =>
        val sideDiff = a - address
        val bottomLeft = address + (sideDiff * -Complex.I[Int])
        val bottomRight = a + (sideDiff * -Complex.I[Int])

        grid.getOrElse(bottomLeft, (false, bottomLeft))._1 && grid.getOrElse(bottomRight, (false, bottomRight))._1
      }
    }.sum

    // > 959
    println(s"Result 2: $result")
  }
}

case object Day3 extends App {
  val input = Files.lines("2026/day3.txt")
  val problem = Day3(input)
  problem.solve1()
  problem.solve2()
}
