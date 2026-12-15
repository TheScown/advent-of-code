package space.scown.adventofcode
package advent2026

import lib.{Files, Problem, Timer}

import scala.annotation.tailrec

case class Day8(input: Vector[String]) extends Problem {
  override def solve1(): Unit = {
    val (seed, start, length) = parse()

    val finalString = expandString(seed, start, length)

    val result = finalString.substring(start - 1, start + length - 1)

    println(s"Result 1: $result")
  }

  override def solve2(): Unit = {
    val (seed, start, length) = parse()
    val realStart = start + 100000000000000L

    // step n requires a string of length 2n - 1
    val stepsToResult = calculateStepsRequired(realStart, length, seed.length)
    val lengthRequiredForLastStep = 2 * stepsToResult - 1
    val lengthAfterPenultimateStep = lengthAfterStep(stepsToResult - 1, seed.length)

    val minimallyExpandedString = expandString(seed, 1, lengthRequiredForLastStep.toInt)

    val result = if (realStart > lengthAfterPenultimateStep) {
      val addedByLastStep = minimallyExpandedString.substring(stepsToResult.toInt - 1, 2 * stepsToResult.toInt - 1)
      val reversed = addedByLastStep.reverse
      val startIndex = (realStart - lengthAfterPenultimateStep).toInt - 1
      reversed.substring(startIndex, startIndex + length)
    }
    else {
      val lengthAfterAntePenultimateStep = lengthAfterStep(stepsToResult - 2, seed.length)
      val addedByPenultimateStep = minimallyExpandedString.substring(stepsToResult.toInt - 1 - 1, 2 * (stepsToResult.toInt - 1) - 1)
      val reversedPenultimate = addedByPenultimateStep.reverse

      val startIndex = (realStart - lengthAfterAntePenultimateStep).toInt - 1
      val prefix = reversedPenultimate.substring(startIndex, reversedPenultimate.length)

      val addedByLastStep = minimallyExpandedString.substring(stepsToResult.toInt - 1, 2 * stepsToResult.toInt - 1)
      val reversed = addedByLastStep.reverse
      val fromLastStep = length - prefix.length
      val suffix = reversed.substring(0, fromLastStep)

      prefix + suffix
    }

    println(s"Result 2: $result")
  }

  def solve2B(): Unit = {
    val (seed, start, length) = parse()
    val realStart = start.toLong + 100000000000000L

    @tailrec
    def helper(remaining: Int, acc: String): String = {
      if (remaining == 0) acc
      else {
        @tailrec
        def findChar(index: Long): Char = {
          if (index - 1 < seed.length) seed(index.toInt - 1)
          else {
            // Running the loop this many times will cover the target range
            val stepsToIndex = calculateStepsRequired(index, 1L, seed.length)
            // After the previous step, the string was this length
            val lengthAfterPreviousStep = lengthAfterStep(stepsToIndex - 1, seed.length)
            // The target character is this many characters into the material that will be appended
            val positionBeforeReverse = index - lengthAfterPreviousStep
            // But we reverse before appending, so we need to count from the end
            val positionAfterReverse = 2 * stepsToIndex - positionBeforeReverse
            findChar(positionAfterReverse)
          }
        }

        val toAppend = findChar(realStart + length - remaining)
        helper(remaining - 1, acc + toAppend)
      }
    }

    val result = helper(length, "")

    println(s"Result 2: $result")
  }

  private def parse(): (String, Int, Int) = {
    val parts = input.map(_.split(":").last.trim)
    (parts(0), parts(1).toInt, parts(2).toInt)
  }

  private def calculateStepsRequired(start: Long, length: Long, seedLength: Int): Long = {
    // n(n + 1)/2 + seedLength = totalLengthRequired
    val totalLengthRequired = start + length - 1
    val c = 2 * (totalLengthRequired - seedLength)
    Math.ceil((-1 + Math.sqrt(1 - 4 * -c)) / 2).toLong
  }

  private def lengthAfterStep(n: Long, seedLength: Int): Long = {
    seedLength + (n * (n + 1)) / 2
  }

  private def expandString(seed: String, start: Int, length: Int): String = {
    @tailrec
    def helper(builder: StringBuilder, n: Int): String = {
      if (builder.length() >= start + length - 1) builder.toString()
      else {
        val toAppend = builder.substring(n - 1, 2 * n - 1)
        helper(builder.append(toAppend.reverse), n + 1)
      }
    }

    helper(new StringBuilder(seed), 1)
  }
}

case object Day8 extends App {
  val input = Files.lines("2026/day8.txt")
  val problem = Day8(input)
  problem.solve1()
  Timer.time(() => problem.solve2())
  Timer.time(() => problem.solve2B())
}
