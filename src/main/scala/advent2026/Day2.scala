package space.scown.adventofcode
package advent2026

import lib.{Files, Problem}

import scala.annotation.tailrec

case class Day2(input: Vector[String]) extends Problem {
  override def solve1(): Unit = {
    val program = parse(input.head.toVector)

    val cycleLength = 6

    val (result, _) = program.foldLeft((0, 0)) { case ((count, position), next) =>
      if (next <= position) (count + cycleLength - position + next, next)
      else (count + next - position, next)
    }

    println(s"Result 1: $result")
  }

  override def solve2(): Unit = {
    @tailrec
    def sortProgram(sorted: Vector[Char], toSort: Vector[Char], sortOrder: Vector[Char]): Vector[Char] = {
      if (sortOrder.isEmpty) sorted
      else {
        val (wanted, unwanted) = toSort.partition(_ == sortOrder.head)
        sortProgram(sorted ++ wanted, unwanted, sortOrder.tail)
      }
    }

    val sortedProgram = sortProgram(Vector(), input.head.toVector, "rvbgyo".toVector)

    val program = parse(sortedProgram)

    val cycleLength = 6

    val (result, _) = program.foldLeft((0, 0)) { case ((count, position), next) =>
      if (next <= position) (count + cycleLength - position + next, next)
      else (count + next - position, next)
    }

    println(s"Result 2: $result")
  }

  private def parse(input: Vector[Char]): Vector[Int] = {
    input.map {
      case 'r' => 0
      case 'o' => 1
      case 'y' => 2
      case 'g' => 3
      case 'b' => 4
      case 'v' => 5
    }
  }
}

case object Day2 extends App {
  val input = Files.lines("2026/day2.txt")
  val problem = Day2(input)
  problem.solve1()
  problem.solve2()
}
