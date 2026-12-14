package space.scown.adventofcode
package advent2026

import lib._

case class Day7(input: Vector[String]) extends Problem {
  override def solve1(): Unit = {
    val mapping = parse()

    // We can reach the shovel without touching ambiguous parts
    val simpleMapping = mapping.map { case (k, v) =>
      k -> v.head
    }

    def solve(label: String, mapping: Map[String, Operation]): Map[String, Operation] = {
      val operation = mapping(label)

      operation match {
        case At(_, _) => mapping
        case From(other, x, y) =>
          val computingOther = solve(other, mapping)
          computingOther(other) match {
            case At(xo, yo) => mapping + (label -> At(xo + x, yo + y))
          }
        case Between(a, b) =>
          val computingA = solve(a, mapping)
          val computingB = solve(b, computingA)

          computingB(a) match {
            case At(ax, ay) => computingB(b) match {
              case At(bx, by) => mapping + (label -> At((ax + bx) / 2, (ay + by) / 2))
            }
          }
      }
    }

    val finalMapping = solve("SHOVEL", simpleMapping)

    val result = finalMapping("SHOVEL") match {
      case At(x, y) => s"${x.toInt},${y.toInt}"
      case op => throw new IllegalStateException(s"SHOVEL not computed, is $op")
    }

    println(s"Result 1: $result")
  }

  override def solve2(): Unit = {
    val mapping = parse()

    val equations = mapping.flatMap {
      case (label, operations) => operations.map {
        case At(x, y) => (Vector((label, BigInt(1))), (BigInt(x.toInt), BigInt(y.toInt)))
        case From(other, x, y) => (Vector((label, BigInt(1)), (other, BigInt(-1))), (BigInt(x.toInt), BigInt(y.toInt)))
        case Between(a, b) => (Vector((label, BigInt(2)), (a, BigInt(-1)), (b, BigInt(-1))), (BigInt(0), BigInt(0)))
      }
    }.toVector

    val variables = equations.flatMap {
      case (lhs, _) => lhs.map(_._1)
    }.distinct

    val variablesWithXAtEnd = variables.filterNot(_ == "X") :+ "X"
    val variableIndices = variablesWithXAtEnd.zipWithIndex.toMap

    val solvableEquations = equations.map {
      case (lhs, rhs) =>
        val lhsVector = Vector.fill(variables.size)(Rational.ZERO[BigInt])
        val updatedLhs = lhs.foldLeft(lhsVector) {
          case (v, (variable, coefficient)) =>
            v.updated(variableIndices(variable), Rational(coefficient, BigInt(1)))
        }

        (updatedLhs :+ Rational(rhs._1, BigInt(1)), updatedLhs :+ Rational(rhs._2, BigInt(1)))
    }

    val xSystem = solvableEquations.map(_._1)
    val ySystem = solvableEquations.map(_._2)

    val xSolution = GaussianElimination.solve(xSystem)
    val ySolution = GaussianElimination.solve(ySystem)

    val x = xSolution.map(_.last).last
    val y = ySolution.map(_.last).last

    val result = s"${x.d},${y.d}"

    println(s"Result 2: $result")
  }

  private def parse(): Map[String, Vector[Operation]] = {
    val atPattern = "([A-Z]+) is at (\\d+),(\\d+)".r
    val fromPattern = "([A-Z]+) is ([+\\-]\\d+),([+\\-]\\d+) from ([A-Z]+)".r
    val betweenPattern = "([A-Z]+) is between ([A-Z]+) and ([A-Z]+)".r

    val pairs = input.map {
      case atPattern(label, x, y) => label -> At(x.toDouble, y.toDouble)
      case fromPattern(label, x, y, other) => label -> From(other, x.toDouble, y.toDouble)
      case betweenPattern(label, a, b) => label -> Between(a, b)
    }

    pairs.groupBy(_._1).map {
      case (k, v) => k -> v.map(_._2)
    }
  }

  sealed trait Operation
  private case class At(x: Double, y: Double) extends Operation
  private case class From(other: String, x: Double, y: Double) extends Operation
  private case class Between(a: String, b: String) extends Operation
}

case object Day7 extends App {
  val input = Files.lines("2026/day7.txt")
  val problem = Day7(input)
  problem.solve1()
  Timer.time(() => problem.solve2())
}
