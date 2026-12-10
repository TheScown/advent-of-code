package space.scown.adventofcode
package lib

import scala.annotation.tailrec
import scala.language.implicitConversions

case object GaussianElimination {
  def solve[T](system: Vector[Vector[Rational[T]]])(implicit n: Integral[T]): Option[Vector[Rational[T]]] = {
    @tailrec
    def helper(system: Vector[Vector[Rational[T]]], index: Int): Option[Vector[Rational[T]]] = {
      if (index == system.size) {
        // We now have a diagonal matrix of ones
        Some(system.map(_.last))
      }
      else {
        val possiblePivot = system(index)(index)
        val maybeSwappedCoefficients = if (possiblePivot != Rational.ZERO(n)) Some(system) else {
          val possiblePivotRows = (index + 1 until system.size).filter(r => system(r)(index) != Rational.ZERO(n))

          if (possiblePivotRows.isEmpty) {
            println("No swap needed")
            None
          }
          else {
            val r = possiblePivotRows.maxBy(r => system(r)(index))

            Some(system.updated(index, system(r)).updated(r, system(index)))
          }
        }

        if (maybeSwappedCoefficients.isEmpty) helper(system, index + 1)
        else {
          val swappedCoefficients = maybeSwappedCoefficients.get
          val pivot = swappedCoefficients(index)(index)

          val dividedRow = swappedCoefficients(index).map(x => x / pivot)
          val rowProcessed = swappedCoefficients.updated(index, dividedRow)

          val remainingRowsProcessed = system.indices.filterNot(_ == index).foldLeft(rowProcessed) { (cfs, i) =>
            val multiplier = -cfs(i)(index)
            val updatedRow = cfs(index).map(r => (r * multiplier).simplify).zip(cfs(i)).map({
              case (a, b) => a + b
            })

            cfs.updated(i, updatedRow)
          }

          helper(remainingRowsProcessed, index + 1)
        }
      }
    }

    helper(system, 0)
  }
}
