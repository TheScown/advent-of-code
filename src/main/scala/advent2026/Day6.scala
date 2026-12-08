package space.scown.adventofcode
package advent2026

import lib.{BFS, Complex, Files, Grid, Problem, UndirectedGraph}

case class Day6(input: Vector[String]) extends Problem {
  override def solve1(): Unit = {
    val graph = parse()

    val grid = buildGrid(graph)

    val result = grid(grid.centre)

    println(s"Result 1: $result")
  }

  override def solve2(): Unit = {
    val graph = parse()

    val nodeGrid: Grid[Int] = buildGrid(graph)

    val correct1 = Complex(47, 30)
    val correct2 = Complex(29, 59)
    val correct3 = Complex(56, 35)

    val delta21 = correct2 - correct1
    val delta31 = correct3 - correct1
    val delta32 = correct3 - correct2

    val correctGrid = BFS.solve(nodeGrid){ grid =>
      val addressOf1 = grid.indexOf(1).get
      val addressOf2 = grid.indexOf(2).get
      val addressOf3 = grid.indexOf(3).get

      (addressOf2 - addressOf1) == delta21 && (addressOf3 - addressOf1) == delta31 && (addressOf3 - addressOf2) == delta32
    } { (grid, _) =>
      Seq(
        grid.flipHorizontally(),
        grid.flipVertically(),
        grid.rotateRight()
      )
    }.get.value

    val translation = correct1 - correctGrid.indexOf(1).get

    val correct2026 = correctGrid.indexOf(2026).get + translation

    val result = s"${correct2026.re},${correct2026.im}"

    println(s"Result 2: $result")
  }

  private def buildGrid(graph: UndirectedGraph[Int]): Grid[Int] = {
    val startCorner = graph.nodes.find(n => graph.neighbours(n).size == 2).get

    val gridEdges = BFS.reachable(startCorner) { node =>
      val neighbours = graph.neighbours(node)

      if (neighbours.size == 2 && node != startCorner) Seq()
      else neighbours.filter(n => graph.neighbours(n).size < 4).toSeq
    }

    val nextCorner = gridEdges.find {
      s => graph.neighbours(s.value).size == 2 && s.value != startCorner
    }.get

    val sideLength = nextCorner.steps

    val grid = Grid.of(sideLength + 1, sideLength + 1, -1)

    grid.zipWithIndex.map(_._2).foldLeft((grid, graph.nodes)) { case ((grid, available), address) =>
      val up = grid.getOrElse(address + Complex.I[Int], -1)
      val left = grid.getOrElse(address - Complex.ONE[Int], -1)

      if (up == -1 && left == -1) (grid.updated(address, startCorner), available - startCorner)
      else if (up == -1) {
        val value = available.find { a =>
          val neighbours = graph.neighbours(a)
          neighbours.size < 4 && neighbours.contains(left)
        }.get

        (grid.updated(address, value), available - value)
      }
      else if (left == -1) {
        val value = available.find { a =>
          val neighbours = graph.neighbours(a)
          neighbours.size < 4 && neighbours.contains(up)
        }.get

        (grid.updated(address, value), available - value)
      }
      else {
        val value = available.find { a =>
          val neighbours = graph.neighbours(a)
          neighbours.contains(up) && neighbours.contains(left)
        }.get

        (grid.updated(address, value), available - value)
      }
    }._1
  }

  private def parse(): UndirectedGraph[Int] = {
    val splitLines = input.map {
      line =>
        val vector = line.split("-").toVector

        (vector.head.toInt, vector.last.split(",").map(_.toInt).toVector)
    }

    val unedgedGraph = UndirectedGraph[Int]()

    splitLines.foldLeft(unedgedGraph) { case (g, (node, edges)) =>
      edges.foldLeft(g + node)((g, dest) => g + dest + UndirectedGraph.Edge(node, dest, 0))
    }
  }
}

case object Day6 extends App {
  val input = Files.lines("2026/day6.txt")
  val problem = Day6(input)
  problem.solve1()
  problem.solve2()
}
