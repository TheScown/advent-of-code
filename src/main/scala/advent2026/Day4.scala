package space.scown.adventofcode
package advent2026

import lib.{Files, Problem}

import scala.annotation.tailrec

case class Day4(input: Vector[String]) extends Problem {
  override def solve1(): Unit = {
    val barcodes = input.map(_.toVector)

    val result = barcodes.map { barcode =>
      (1 to barcode.size).find { length =>
        canBePrintedIn(barcode, length)
      }.get
    }.sum

    println(s"Result 1: $result")
  }

  override def solve2(): Unit = {
    val barcode = input.mkString("").toVector

    val result = (1 to barcode.size).find { i =>
      canBePrintedIn(barcode, i)
    }.get

    println(s"Result 2: $result")
  }

  private def canBePrintedIn(barcode: Vector[Char], length: Int): Boolean = {
    val testVector = Vector.fill(length)('?')

    @tailrec
    def processParts(testVector: Vector[Char], parts: Vector[Vector[Char]]): Boolean = {
      if (parts.isEmpty) true
      else {
        val nextPart = parts.head

        @tailrec
        def processPairs(testVector: Vector[Char], pairs: Vector[((Char, Int), Char)]): (Boolean, Vector[Char]) = {
          if (pairs.isEmpty) (true, testVector)
          else {
            pairs.head match {
              case (_, '?') => processPairs(testVector, pairs.tail)
              case (('?', i), c) => processPairs(testVector.updated(i, c), pairs.tail)
              case ((c1, _), c2) if c1 == c2 => processPairs(testVector, pairs.tail)
              case ((c1, _), c2) if c1 != c2 => (false, testVector)
            }
          }
        }

        val (valid, updatedTestVector) = processPairs(testVector, testVector.zipWithIndex.zip(nextPart))

        if (valid) processParts(updatedTestVector, parts.tail)
        else false
      }
    }

    processParts(testVector, barcode.grouped(length).toVector)
  }
}

case object Day4 extends App {
  val input = Files.lines("2026/day4.txt")
  val problem = Day4(input)
  problem.solve1()
  problem.solve2()
}
