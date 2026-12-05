package space.scown.adventofcode
package advent2026

import lib.{BFS, Files, Problem}

import scala.util.parsing.combinator.RegexParsers

case class Day5(input: Vector[String]) extends Problem {
  override def solve1(): Unit = {
    val buttons = parse()

    val initialState = (0, 0)

    val reachableNumbers = BFS.reachable(initialState) { case (value, buttonPresses) =>
      if (buttonPresses == 3) Seq()
      else {
        val newValues = applyButtons(buttons, value)

        newValues.map(n => (n, buttonPresses + 1))
      }
    }.map(_.value._1)

    val result = reachableNumbers.sum

    println(s"Result 1: $result")
  }

  override def solve2(): Unit = {
    val buttons = parse()

    val initialState = 0

    val reachableNumbers = BFS.reachable(initialState) { value =>
      val newValues = applyButtons(buttons, value)

      newValues.filterNot(n => n.toString.length > 4)
    }.map(_.value)

    val result = reachableNumbers.sum

    println(s"Result 2: $result")
  }

  private def applyButtons(buttons: Vector[Button], value: Int): Vector[Int] = {
    val stringValue = value.toString

    buttons.map {
      case Append(a) => value match {
        case 0 => a
        case _ => (stringValue + a.toString).toInt
      }
      case Multiply(a) => value * a
      case Divide(a) => value / a
      case Replace(a, b) => stringValue.replaceAll(a.toString, b.toString).toInt
      case Octal() => Integer.toOctalString(value).toInt
      case Backspace() => value match {
        case 0 => 0
        case _ =>
          val newString = stringValue.substring(0, stringValue.length - 1)
          if (newString.isEmpty) 0 else newString.toInt
      }
    }
  }

  private def parse(): Vector[Button] = {
    Grammar.parseAll(Grammar.buttons, input.head) match {
      case Grammar.Success(buttons, _) => buttons.toVector
    }
  }

  private sealed trait Button
  private case class Append(a: Int) extends Button
  private case class Multiply(a: Int) extends Button
  private case class Divide(a: Int) extends Button
  private case class Replace(a: Int, b: Int) extends Button
  private case class Octal() extends Button
  private case class Backspace() extends Button

  private case object Grammar extends RegexParsers {
    def buttons: Parser[List[Button]] = rep(button)
    private def button: Parser[Button] = "[" ~> (replace | append | multiply | divide | octal | backspace) <~ "]"

    private def append: Parser[Append] = number ^^ (a => Append(a))
    private def multiply: Parser[Multiply] = ("\\*".r ~> number) ^^ (a => Multiply(a))
    private def divide: Parser[Divide] = "/" ~> number ^^ (a => Divide(a))
    private def replace: Parser[Replace] = number ~ ("->".r ~> number) ^^ {
      case a ~ b => Replace(a, b)
    }
    private def octal: Parser[Octal] = "oct" ^^ (_ => Octal())
    private def backspace: Parser[Backspace] = "bksp" ^^ (_ => Backspace())

    private def number: Parser[Int] = "\\d+".r ^^ (s => s.toInt)
  }
}

case object Day5 extends App {
  val input = Files.lines("2026/day5.txt")
  val problem = Day5(input)
  problem.solve1()
  problem.solve2()
}
