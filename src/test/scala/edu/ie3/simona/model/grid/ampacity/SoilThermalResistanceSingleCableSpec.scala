/*
 * © 2026. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.model.grid.ampacity

import edu.ie3.simona.model.grid.ampacity.SoilThermalResistanceCalculations.{
  calcGeometricFactor,
  calcThermalResistanceToSoilDryZone,
  calcThermalResistanceToSoilSingleCable,
}
import edu.ie3.simona.model.grid.ampacity.SoilBoundaryReflection.calcBoundaryReflectionFactor
import edu.ie3.simona.model.grid.ampacity.SoilThermalResistanceSingleCable.*

import edu.ie3.simona.test.common.UnitSpec
import edu.ie3.simona.test.common.input.SoilInputTestData
import edu.ie3.util.quantities.energy.WattsPerMeter
import edu.ie3.util.quantities.thermal.{KelvinMetersPerWatt, ThermalResistivity}

import squants.thermal.{Celsius, Temperature}
import squants.Meters

class SoilThermalResistanceSingleCableSpec
    extends UnitSpec
    with SoilInputTestData {

  implicit val resistanceTolerance: ThermalResistivity = KelvinMetersPerWatt(
    1e-10
  )
  implicit val tolerance: Double = 1e-10
  implicit val temperatureTolerance: Temperature = Celsius(1e-3)

  "calculate correctly the reflection factor for a plane boundary" in {
    val cases = Table(
      (
        "soilResistivity",
        "boundaryResistivity",
        "expectedFactor",
      ),
      (0.7, 1.5, 0.3636363636), // higher resistivity beyond boundary
      (0.7, 0.4, -0.2727272727), // lower resistivity beyond boundary
      (1.0, 1.0, 0.0), // homogeneous limit
    )
    forAll(cases) { (soilResistivity, boundaryResistivity, expectedFactor) =>
      val actual = calcBoundaryReflectionFactor(
        KelvinMetersPerWatt(soilResistivity),
        KelvinMetersPerWatt(boundaryResistivity),
      )
      actual should approximate(expectedFactor)
    }
  }

  "return the correct thermal resistance to soil for a cable beneath a horizontal layer" in {
    val cases = Table(
      (
        "soilResistivity",
        "layerResistivity",
        "depthCable",
        "cableDiameter",
        "layerThickness",
        "expectedRes",
      ),
      // S&M 1992 Table 1: rs=0.02, h=0.7; Table 1 values differ slide for unknown reasons and have been checked against the given formula.
      (0.7, 1.5, -0.7, 0.04, 0.1, 0.4904555111),
      (0.7, 1.5, -0.7, 0.04, 0.2, 0.5066438750),
      (0.7, 1.5, -0.7, 0.04, 0.3, 0.5231455686),
      (0.7, 1.5, -0.7, 0.04, 0.4, 0.5413049235),
      (0.7, 1.5, -0.7, 0.04, 0.5, 0.5635102455),
      (0.7, 1.5, -0.7, 0.04, 0.6, 0.5967974348),
      (0.7, 1.5, -0.7, 0.04, 0.65, 0.6273015281),
      (1.0, 0.7, -0.7, 0.04, 0.1, 0.6691662667),
      (1.0, 0.7, -0.7, 0.04, 0.2, 0.6616204702),
      (1.0, 0.7, -0.7, 0.04, 0.65, 0.5882828098),
    )
    forAll(cases) {
      (
          soilResistivity,
          layerResistivity,
          depthCable,
          cableDiameter,
          layerThickness,
          expectedRes,
      ) =>
        val actual = calcThermalResistanceToSoilHorizontalLayerBeneath(
          KelvinMetersPerWatt(soilResistivity),
          KelvinMetersPerWatt(layerResistivity),
          Meters(depthCable),
          Meters(cableDiameter),
          Meters(layerThickness),
        )
        actual should approximate(KelvinMetersPerWatt(expectedRes))
    }
  }

  "reduce to the homogeneous single cable resistance for a cable beneath a horizontal layer with equal resistivities" in {
    val soilRes = KelvinMetersPerWatt(0.7)
    val depth = Meters(-0.7)
    val cableDia = Meters(0.04)
    val layerThick = Meters(0.2)
    val actual = calcThermalResistanceToSoilHorizontalLayerBeneath(
      soilRes,
      soilRes,
      depth,
      cableDia,
      layerThick,
    )
    val expected =
      calcThermalResistanceToSoilSingleCable(soilRes, depth, cableDia)
    {
      // The image-source geometric factor ln(2*h/r_s) matches the Kennelly
      // factor ln(u + sqrt(u^2 - 1)) only up to O(1/u^2), so a looser
      // tolerance applies for the homogeneous limit.
      implicit val looseResistanceTolerance: ThermalResistivity =
        KelvinMetersPerWatt(1e-4)
      actual should approximate(expected)
    }
  }

  "throw an exception if the cable is not below the horizontal layer interface" in {
    an[IllegalArgumentException] should be thrownBy {
      calcThermalResistanceToSoilHorizontalLayerBeneath(
        KelvinMetersPerWatt(0.7),
        KelvinMetersPerWatt(1.5),
        Meters(-0.5),
        Meters(0.04),
        Meters(0.7),
      )
    }
  }

  "return the correct thermal resistance to soil for a cable within a horizontal layer" in {
    val cases = Table(
      (
        "layerResistivity",
        "distanceToLowerBoundary",
        "expectedRes",
      ),
      // S&M 1992 Table 2: rs=0.02, h=0.7, rho1=0.7
      (1.5, 0.05, 0.5531578988),
      (1.5, 0.1, 0.5293632277),
      (1.5, 0.2, 0.5088384700),
      (1.5, 0.4, 0.4929826797),
      (1.5, 0.6, 0.4862278640),
      (1.5, 1.0, 0.4802919054),
      (1.5, 1.5, 0.4773154155),
      (1.2, 0.05, 0.5316712047),
      (1.2, 0.1, 0.5143726969),
      (1.2, 0.2, 0.4994048492),
      (1.2, 0.4, 0.4877962148),
      (1.2, 0.6, 0.4828345623),
      (1.2, 1.0, 0.4784648093),
      (1.2, 1.5, 0.4762699585),
      (0.4, 0.05, 0.4087599175),
      (0.4, 0.1, 0.4272378551),
      (0.4, 0.2, 0.4435553044),
      (0.4, 0.4, 0.4565374277),
      (0.4, 0.6, 0.4622033377),
      (0.4, 1.0, 0.4672634417),
      (0.4, 1.5, 0.4698323905),
    )
    forAll(cases) { (layerResistivity, distanceToLowerBoundary, expectedRes) =>
      val actual = calcThermalResistanceToSoilHorizontalLayerWithin(
        KelvinMetersPerWatt(0.7),
        KelvinMetersPerWatt(layerResistivity),
        Meters(distanceToLowerBoundary),
        Meters(0.7),
        Meters(0.04),
      )
      actual should approximate(KelvinMetersPerWatt(expectedRes))
    }
  }

  "reduce to the homogeneous single cable resistance for a cable within a horizontal layer with equal resistivities" in {
    val soilRes = KelvinMetersPerWatt(0.7)
    val cableDia = Meters(0.04)
    val distToLower = Meters(0.2)
    val distToSurface = Meters(0.7)
    val actual = calcThermalResistanceToSoilHorizontalLayerWithin(
      soilRes,
      soilRes,
      distToLower,
      distToSurface,
      cableDia,
    )
    val expected =
      calcThermalResistanceToSoilSingleCable(
        soilRes,
        distToSurface * -1,
        cableDia,
      )
    {
      // The image-source geometric factor ln(2*h/r_s) matches the Kennelly
      // factor ln(u + sqrt(u^2 - 1)) only up to O(1/u^2), so a looser
      // tolerance applies for the homogeneous limit.
      implicit val looseResistanceTolerance: ThermalResistivity =
        KelvinMetersPerWatt(1e-4)
      actual should approximate(expected)
    }
  }

  "throw an exception if the distance to the lower boundary or surface of the horizontal layer is not positive" in {
    an[IllegalArgumentException] should be thrownBy {
      calcThermalResistanceToSoilHorizontalLayerWithin(
        KelvinMetersPerWatt(0.7),
        KelvinMetersPerWatt(1.5),
        Meters(0.0),
        Meters(0.7),
        Meters(0.04),
      )
    }
  }

  "return wet-soil resistance when no dry zone can form" in {
    val depth = Meters(-0.7)
    val cableDiameter = Meters(0.04)
    val wetResistivity = KelvinMetersPerWatt(1.0)
    val lnK = calcGeometricFactor(depth, cableDiameter)
    val lossesAtThreshold = (2 * math.Pi * 15.0) / lnK
    val losses = Seq(
      WattsPerMeter(lossesAtThreshold),
      WattsPerMeter(lossesAtThreshold / 2.0),
    )
    val expected = calcThermalResistanceToSoilSingleCable(
      wetResistivity,
      depth,
      cableDiameter,
    )

    losses.foreach { cableLosses =>
      val actual = calcThermalResistanceToSoilDryZone(
        defaultSoilType,
        depth,
        cableDiameter,
        cableLosses,
      )
      actual should approximate(expected)
    }
  }
}
