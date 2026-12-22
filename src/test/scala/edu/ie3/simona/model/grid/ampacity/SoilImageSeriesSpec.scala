/*
 * © 2026. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.model.grid.ampacity

import edu.ie3.simona.model.grid.ampacity.SoilImageSeries.{
  IMAGE_SERIES_MAX_TERMS,
  calcImageSeriesCoefficients,
  isImageSeriesConverged,
  sumImageSeries,
}
import edu.ie3.simona.test.common.UnitSpec
import edu.ie3.util.quantities.thermal.KelvinMetersPerWatt

import scala.math.*

class SoilImageSeriesSpec extends UnitSpec {

  implicit val tolerance: Double = 1e-10

  "calculate the correct image series coefficients for a layer boundary" in {
    val cases = Table(
      (
        "soilResistivity",
        "layerResistivity",
        "expectedM1",
      ),
      (0.7, 1.5, 0.3636363636), // higher resistivity beyond boundary
      (0.7, 0.4, -0.2727272727), // lower resistivity beyond boundary
      (1.0, 1.0, 0.0), // homogeneous limit
    )
    forAll(cases) { (soilResistivity, layerResistivity, expectedM1) =>
      val coefficients = calcImageSeriesCoefficients(
        KelvinMetersPerWatt(soilResistivity),
        KelvinMetersPerWatt(layerResistivity),
      )

      coefficients.m1 should approximate(expectedM1)
      coefficients.n1 + coefficients.n2 should approximate(2.0)
      coefficients.p should approximate(
        -coefficients.m1 * coefficients.n1 * coefficients.n2
      )
      coefficients.q should approximate(coefficients.m1 * coefficients.m1)
    }
  }

  "sum a convergent image series to its series value" in {
    val sums = sumImageSeries(
      i => Vector(pow(0.5, i)),
      isImageSeriesConverged,
    )
    sums should have size 1
    sums(0) should approximate(1.0)
  }

  "sum multiple image series simultaneously" in {
    val sums = sumImageSeries(
      i => Vector(pow(0.5, i), 2.0 * pow(0.5, i)),
      isImageSeriesConverged,
    )
    sums should have size 2
    sums(0) should approximate(1.0)
    sums(1) should approximate(2.0)
  }

  "throw if the series does not converge within the maximum number of terms" in {
    var termsEvaluated = 0
    val exception = intercept[IllegalStateException] {
      sumImageSeries(
        _ => {
          termsEvaluated += 1
          Vector(1.0)
        },
        (_, _, _) => false,
      )
    }
    termsEvaluated shouldBe IMAGE_SERIES_MAX_TERMS
    exception.getMessage shouldBe
      s"Image series did not converge after $IMAGE_SERIES_MAX_TERMS terms."
  }

  "stop as soon as the convergence predicate returns true" in {
    val sums = sumImageSeries(
      i => Vector(pow(2.0, i - 1)),
      (i, _, _) => i >= 3,
    )
    sums(0) shouldBe 7.0
  }

  "report relative convergence of image series terms correctly" in {
    isImageSeriesConverged(
      1,
      Vector(1e-13),
      Vector(1.0),
    ) shouldBe true
    isImageSeriesConverged(
      1,
      Vector(1e-9),
      Vector(1.0),
    ) shouldBe false
    isImageSeriesConverged(
      1,
      Vector(1e-13, 1e-13),
      Vector(1.0, 1.0),
    ) shouldBe true
    isImageSeriesConverged(
      1,
      Vector(1e-13, 1e-9),
      Vector(1.0, 1.0),
    ) shouldBe false
  }
  "report convergence for a series with a zero running sum" in {
    isImageSeriesConverged(
      1,
      Vector(0.0),
      Vector(0.0),
    ) shouldBe true
    isImageSeriesConverged(
      1,
      Vector(1.0),
      Vector(0.0),
    ) shouldBe false
  }
}
