package space.scown.adventofcode
package advent2026

import lib._

import scala.annotation.tailrec

case class Day9(input: Vector[String]) extends Problem {
  override def solve1(): Unit = {
    val grid = Grid(input.map(_.toVector))

    val finalGrid = fillTrivialValues(grid, UnionFind(grid.size)).get._1

    val result = cost(finalGrid)

    println(s"Result 1: $result")
  }

  override def solve2(): Unit = {
    val grid = Grid(input.map(_.toVector))

    val wallCount = grid.count(_ == '#')

    // Mark anything connected in the input as connected
    val connections = buildConnections(grid)

    val initialState = (grid, connections)

    // The top left corner is always F, so to the right makes a reasonable starting point
    val (finalGrid, _) = DFS.solve(initialState)(s => s._2.componentCount == 1 + wallCount && s._1.count(_ == '.') == 0) { case ((grid, connections), _) =>
      val emptySpace = grid.zipWithIndex.find(_._1 == '.').get._2
      val usableNeighbours = getUsableNeighbours(grid, emptySpace)
      val (emptyNeighbours, placedNeighbours) = usableNeighbours.partition(_._2 == '.')

      val neighbourCombinations = if (placedNeighbours.size == 3 || placedNeighbours.size == 4) {
        // We've built a junction, so this state is invalid
        Vector()
      }
      else if (placedNeighbours.size == 2) {
        // This should be caught by the fill trivial step below, but is included here for completeness
        Vector(Vector(placedNeighbours.head, placedNeighbours.last))
      }
      else if (placedNeighbours.size == 1) {
        // Pair the placed neighbour with empty neighbour
        emptyNeighbours.map(empty => Vector(empty, placedNeighbours.head))
      }
      else {
        // We have four empty neighbours, pair them all
        emptyNeighbours.combinations(2).toVector
      }

      val newGrids = neighbourCombinations.filter { ns =>
        // If the neighbours are already connected, this would close a loop (the final tying of the knot is by definition trivial)
        connections.find(addressToId(ns.head._1 + emptySpace, grid)) != connections.find(addressToId(ns.last._1 + emptySpace, grid))
      }.map { ns =>
        // Connect the newly placed piece to its placed neighbours
        val newConnections = UnionFind(connections)
        if (grid(ns.head._1 + emptySpace) != '.') newConnections.union(addressToId(emptySpace, grid), addressToId(ns.head._1 + emptySpace, grid))
        if (grid(ns.last._1 + emptySpace) != '.') newConnections.union(addressToId(emptySpace, grid), addressToId(ns.last._1 + emptySpace, grid))

        val newChar = joinTwoNeighbours(ns)
        (grid.updated(emptySpace, newChar), newConnections)
      }.map {
        // Fill in any trivial values which can now be filled in (returns None in the event of a paradox)
        case (grid, connections) => fillTrivialValues(grid, connections)
      }.filter(_.isDefined).map(_.get)

      newGrids
    }.get.value

    val result = cost(finalGrid)

    println(s"Result 2: $result")
  }

  private def buildConnections(grid: Grid[Char]): UnionFind = {
    val unionFind = UnionFind(grid.size)

    grid.zipWithIndex.filter { case (c, _) => c != '.' && c != '#' }.foreach { case (c, address) =>
      val deltas = (c match {
        case '|' => Vector(Complex.I[Int], -Complex.I[Int])
        case '-' => Vector(Complex.ONE[Int], -Complex.ONE[Int])
        case 'F' => Vector(Complex.ONE[Int], -Complex.I[Int])
        case '7' => Vector(-Complex.ONE[Int], -Complex.I[Int])
        case 'L' => Vector(Complex.ONE[Int], Complex.I[Int])
        case 'J' => Vector(-Complex.ONE[Int], Complex.I[Int])
      }).filter(d => grid(address + d) != '.')

      val id = addressToId(address, grid)
      val otherIds = deltas.map(delta => addressToId(address + delta, grid))

      otherIds.foreach(x => unionFind.union(id, x))
    }

    unionFind
  }

  private def addressToId(address: Complex[Int], grid: Grid[Char]): Int = {
    grid.rowLength * -address.im + address.re
  }

  @tailrec
  private def fillTrivialValues(grid: Grid[Char], connections: UnionFind): Option[(Grid[Char], UnionFind)] = {
    val wallCount = grid.count(_ == '#')
    val workToDo = grid.zipWithIndex.filter(_._1 == '.')

    def join(grid: Grid[Char], address: Complex[Int], usableNeighbours: Vector[(Complex[Int], Char)], modificationCount: Int): (Grid[Char], Int, Boolean) = {
      val id = addressToId(address, grid)
      val neighbourIds = usableNeighbours.map(p => addressToId(p._1 + address, grid))
      val components = neighbourIds.map(connections.find)

      // Walls never join, 1 component for the almost loop and one for the final empty piece
      if (components.toSet.size == 1 && connections.componentCount > wallCount + 2) {
        (grid, modificationCount, false)
      }
      else {
        // Connect the address to its placed neighbours
        usableNeighbours.foreach { case (delta, c) =>
          if (c != '.') connections.union(id, addressToId(delta + address, grid))
        }
        val newChar = joinTwoNeighbours(usableNeighbours)

        (grid.updated(address, newChar), modificationCount + 1, true)
      }
    }

    val (updatedGrid, modificationCount, valid) = workToDo.foldLeft((grid, 0, true)) {
      case ((grid, modificationCount, valid), (_, address)) =>
        if (!valid) (grid, modificationCount, valid)
        else {
          val usableNeighbours = getUsableNeighbours(grid, address)

          if (usableNeighbours.size == 2) {
            // If there are only two usable neighbours, we just join them
            join(grid, address, usableNeighbours, modificationCount)
          }
          else {
            val placedNeighbours = usableNeighbours.filter(_._2 != '.')

            // If there are two placed neighbours, join to them
            if (placedNeighbours.size == 2) {
              join(grid, address, placedNeighbours, modificationCount)
            }
            else {
              // No trivial value to place
              (grid, modificationCount, valid)
            }
          }
        }
    }

    // If valid is set to false, we have to close a loop early
    if (!valid) None
    // No more trivial placements
    else if (modificationCount == 0) Some(updatedGrid, connections)
    // Do another round
    else fillTrivialValues(updatedGrid, connections)
  }

  /**
   * Finds neighbours of the address which are either empty or have a connecting pipe
   * Avoids dealing with # and grid edges elsewhere
   */
  private def getUsableNeighbours(grid: Grid[Char], address: Complex[Int]): Vector[(Complex[Int], Char)] = {
    val neighbours = grid.neighbours(address).toVector
    val neighbourValues = neighbours.map(n => (n - address, grid(n)))
    val neighboursWithoutWalls = neighbourValues.filterNot(_._2 == '#')

    neighboursWithoutWalls.filterNot { case (delta, value) =>
      delta match {
        case Complex(1, 0) => value == 'F' | value == 'L' | value == '|'
        case Complex(-1, 0) => value == '7' | value == 'J' | value == '|'
        case Complex(0, 1) => value == 'L' | value == 'J' | value == '-'
        case Complex(0, -1) => value == '7' | value == 'F' | value == '-'
      }
    }
  }

  /**
   * @return The character which joins the two provided neighbour deltas
   */
  private def joinTwoNeighbours(usableNeighbours: IndexedSeq[(Complex[Int], Char)]): Char = {
    if (usableNeighbours.size != 2) throw new IllegalStateException(s"$usableNeighbours has size > 2")

    val deltas = usableNeighbours.map(_._1)

    val newChar = if (deltas.contains(Complex.ONE[Int])) {
      if (deltas.contains(-Complex.ONE[Int])) '-'
      else if (deltas.contains(Complex.I[Int])) 'L'
      else 'F'
    }
    else if (deltas.contains(Complex.I[Int])) {
      if (deltas.contains(-Complex.I[Int])) '|'
      else 'J'
    }
    else '7'

    newChar
  }

  private def cost(finalGrid: Grid[Char]): Long = {
    finalGrid.zipWithIndex.map { case (c, address) =>
      val baseCost = c match {
        case '|' => 2
        case '-' => 3
        case 'F' => 5
        case '7' => 7
        case 'L' => 11
        case 'J' => 13
        case '.' => 0
        case '#' => 0
      }

      val positionFactor = 1 + 1000 * address.re + (-address.im)

      (baseCost * positionFactor).toLong
    }.sum
  }
}

case object Day9 extends App {
  val input = Files.lines("2026/day9.txt")
  val problem = Day9(input)
  problem.solve1()
  Timer.time(() => problem.solve2())
}
