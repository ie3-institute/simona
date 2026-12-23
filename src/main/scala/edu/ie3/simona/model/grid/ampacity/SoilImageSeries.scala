/*
 * © 2026. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.model.grid.ampacity

import edu.ie3.simona.model.grid.ampacity.SoilBoundaryReflection.calcBoundaryReflectionFactor
import edu.ie3.util.quantities.thermal.ThermalResistivity

import scala.math.abs

/** Shared helpers for image-source series calculations in non-uniform soil.
  * Reference: Slaninka and Morgan, "External thermal resistance of power cable
  * in non-uniform soil", IEE Proceedings A, 139(3) (1992).
  */
object SoilImageSeries {

  /** Maximum number of terms to sum per image-source series.
    */
  private[ampacity] final val IMAGE_SERIES_MAX_TERMS: Int = 1000

  /** Relative convergence tolerance for image-source series sums.
    */
  private[ampacity] final val IMAGE_SERIES_CONVERGENCE_TOLERANCE: Double =
    1e-12

  /** Image-source series coefficients for a cable in medium I at a horizontal
    * boundary to medium II. Reference: Slaninka and Morgan, "External thermal
    * resistance of power cable in non-uniform soil", IEE Proceedings A, 139(3)
    * (1992), eqns. (6)-(9).
    *
    * @param m1
    *   The thermal reflection factor of the boundary.
    * @param n1
    *   The resistivity ratio coefficient of medium I.
    * @param n2
    *   The resistivity ratio coefficient of medium II.
    * @param p
    *   The coefficient of the first image series.
    * @param q
    *   The decay factor of the image series.
    */
  private[ampacity] final case class ImageSeriesCoefficients(
      m1: Double,
      n1: Double,
      n2: Double,
      p: Double,
      q: Double,
  )

  /** Calculates the image-source series coefficients for a medium I / medium II
    * horizontal layer boundary.
    *
    * @param soilResistivity
    *   The thermal resistivity of medium I.
    * @param layerResistivity
    *   The thermal resistivity of medium II.
    * @return
    *   The image-source series coefficients for the layer boundary.
    */
  private[ampacity] def calcImageSeriesCoefficients(
      soilResistivity: ThermalResistivity,
      layerResistivity: ThermalResistivity,
  ): ImageSeriesCoefficients = {
    val rho1 = soilResistivity.toKelvinMetersPerWatt
    val rho2 = layerResistivity.toKelvinMetersPerWatt
    val m1 =
      calcBoundaryReflectionFactor(soilResistivity, layerResistivity)
    val m2 = -m1
    val n1 = 2 * rho1 / (rho1 + rho2)
    val n2 = 2 * rho2 / (rho1 + rho2)
    val p = m2 * n1 * n2
    val q = m2 * m2
    ImageSeriesCoefficients(m1, n1, n2, p, q)
  }

  /** Iteratively sums the terms of one or more image-source series.
    *
    * @param term
    *   Function that returns the term of each series for a given iteration `i`,
    *   starting at 1.
    * @param isConverged
    *   Predicate that receives the current iteration `i`, the terms of this
    *   iteration, and the running sums. Iteration stops as soon as it returns
    *   `true`.
    * @return
    *   The sums of the series.
    */
  private[ampacity] def sumImageSeries(
      term: Int => Vector[Double],
      isConverged: (Int, Vector[Double], Vector[Double]) => Boolean,
  ): Vector[Double] = {
    @annotation.tailrec
    def loop(i: Int, sums: Vector[Double]): Vector[Double] = {
      val terms = term(i)
      val initSums = if sums.isEmpty then Vector.fill(terms.size)(0.0) else sums
      val newSums = initSums.zip(terms).map((sum, termValue) => sum + termValue)
      if isConverged(i, terms, newSums) then newSums
      else if i >= IMAGE_SERIES_MAX_TERMS then
        throw new IllegalStateException(
          s"Image series did not converge after $IMAGE_SERIES_MAX_TERMS terms."
        )
      else loop(i + 1, newSums)
    }

    loop(1, Vector.empty[Double])
  }

  /** Checks whether all image-source series terms are small compared to their
    * running sums, using the relative convergence tolerance
    * [[IMAGE_SERIES_CONVERGENCE_TOLERANCE]].
    *
    * @param i
    *   The current iteration, part of the convergence predicate signature,
    *   unused for the relative criterion.
    * @param terms
    *   The terms of the current iteration.
    * @param sums
    *   The running sums of the series.
    * @return
    *   Whether all series have converged.
    */
  private[ampacity] def isImageSeriesConverged(
      i: Int,
      terms: Vector[Double],
      sums: Vector[Double],
  ): Boolean =
    terms
      .zip(sums)
      .forall((term, sum) =>
        if sum == 0.0 then term == 0.0
        else abs(term) < IMAGE_SERIES_CONVERGENCE_TOLERANCE * abs(sum)
      )
}
