package space.scown.adventofcode
package advent2026

import lib.{Files, Problem}

case class Day1(input: Vector[String]) extends Problem {
  override def solve1(): Unit = {
    val ids = input.map(_.toInt)
    val counts = ids.groupBy(identity).map {
      case (k, v) => (k, v.size)
    }
    val result = counts.toVector.sortBy(-_._2).map(_._1).take(3).product

    println(s"Result 1: $result")
  }

  override def solve2(): Unit = {
    val ids = input.map(_.toInt)
    val counts = ids.groupBy(identity).map {
      case (k, v) => (k, v.size)
    }
    val result = counts.toVector.sortBy(_._2).map(_._1).take(3).product

    println(s"Result 2: $result")
  }
}

case object Day1 extends App {
  val input = Files.lines("2026/day1.txt")
  val problem = Day1(input)
  problem.solve1()
  problem.solve2()
}
