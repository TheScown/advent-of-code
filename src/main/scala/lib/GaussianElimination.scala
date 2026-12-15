package space.scown.adventofcode
package lib

import scala.annotation.tailrec
import scala.language.implicitConversions

case object GaussianElimination {
  def solve[T](system: Vector[Vector[Rational[T]]])(implicit n: Integral[T]): Vector[Vector[Rational[T]]] = {
    @tailrec
    def helper(system: Vector[Vector[Rational[T]]], rowIndex: Int, columnIndex: Int): Vector[Vector[Rational[T]]] = {
      if (rowIndex == system.size || columnIndex == system.head.size - 1) {
        // We now have a diagonal matrix of ones
        system
      }
      else {
        val possiblePivot = system(rowIndex)(columnIndex)
        val maybeSwappedCoefficients = if (possiblePivot != Rational.ZERO(n)) Some(system) else {
          val possiblePivotRows = (rowIndex + 1 until system.size).filter(r => system(r)(columnIndex) != Rational.ZERO(n))

          if (possiblePivotRows.isEmpty) {
            None
          }
          else {
            val r = possiblePivotRows.maxBy(r => system(r)(columnIndex))

            Some(system.updated(rowIndex, system(r)).updated(r, system(rowIndex)))
          }
        }

        if (maybeSwappedCoefficients.isEmpty) helper(system, rowIndex, columnIndex + 1)
        else {
          val swappedCoefficients = maybeSwappedCoefficients.get
          val pivot = swappedCoefficients(rowIndex)(columnIndex)

          val dividedRow = swappedCoefficients(rowIndex).map(x => x / pivot)
          val rowProcessed = swappedCoefficients.updated(rowIndex, dividedRow)

          val remainingRowsProcessed = system.indices.filterNot(_ == rowIndex).foldLeft(rowProcessed) { (cfs, i) =>
            val multiplier = -cfs(i)(columnIndex)
            val updatedRow = cfs(rowIndex).map(r => (r * multiplier).simplify).zip(cfs(i)).map({
              case (a, b) => a + b
            })

            cfs.updated(i, updatedRow)
          }

          helper(remainingRowsProcessed, rowIndex + 1, columnIndex + 1)
        }
      }
    }

    helper(system, 0, 0)
  }
}
