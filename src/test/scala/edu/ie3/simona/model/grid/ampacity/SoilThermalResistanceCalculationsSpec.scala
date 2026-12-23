/*
 * © 2026. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.model.grid.ampacity
import edu.ie3.datamodel.models.input.SoilType
import edu.ie3.simona.model.grid.ampacity.SoilThermalResistanceCalculations.*
import edu.ie3.simona.test.common.UnitSpec
import edu.ie3.simona.test.common.input.SoilInputTestData
import edu.ie3.util.quantities.PowerSystemUnits.{
  JOULE_PER_CUBIC_METRE_KELVIN,
  KELVIN_METRE_PER_WATT,
}
import edu.ie3.util.quantities.energy.{PowerPerLength, WattsPerMeter}
import edu.ie3.util.quantities.thermal.*
import edu.ie3.util.scala.quantities.QuantityConversionUtils.*
import squants.Meters
import squants.space.Length
import tech.units.indriya.quantity.Quantities
import tech.units.indriya.unit.Units.CELSIUS

import java.util.UUID
import javax.measure.quantity.Temperature as MeasureTemperature
import scala.math.*
class SoilThermalResistanceCalculationsSpec
    extends UnitSpec
    with SoilInputTestData {

  implicit val resistanceTolerance: ThermalResistivity = KelvinMetersPerWatt(
    1e-10
  )
  implicit val capacityTolerance: ThermalCapacityPerLength =
    JoulesPerMeterKelvin(1e-8)
  implicit val lengthTolerance: Length = Meters(1e-10)

  private val drySoilType: SoilType = new SoilType(
    UUID.randomUUID(),
    "DrySoil",
    Quantities.getQuantity(2.5, KELVIN_METRE_PER_WATT),
    Quantities.getQuantity(4.0, KELVIN_METRE_PER_WATT),
    Quantities.getQuantity(2.0e6, JOULE_PER_CUBIC_METRE_KELVIN),
    Quantities.getQuantity(35.0, CELSIUS),
  )
  private val temperatureDifference: tech.units.indriya.ComparableQuantity[
    MeasureTemperature
  ] = Quantities.getQuantity(10.0, CELSIUS)
  "calcThermalResistanceToSoilThreeSingleCoreFlatFormationDistance" should {
    "return the expected thermal resistivity for a flat formation of three single core cables" in {
      val cases = Table(
        (
          "soilResistivity",
          "depthCables",
          "diameterCableB",
          "distanceOfCables",
          "lossesCableA",
          "lossesCableB",
          "lossesCableC",
          "expectedRes",
        ),
        (
          1.0,
          -0.8,
          0.04,
          0.1,
          25.0,
          25.0,
          25.0,
          (1.0 / (2 * Pi)) * (
            calcGeometricFactor(Meters(-0.8), Meters(0.04)) +
              2.0 * log(sqrt(pow(0.1, 2) + pow(2 * 0.8, 2)) / 0.1)
          ),
        ),
        (
          0.7,
          -0.6,
          0.03,
          0.15,
          10.0,
          30.0,
          20.0,
          (0.7 / (2 * Pi)) * (
            calcGeometricFactor(Meters(-0.6), Meters(0.03)) +
              (10.0 / 30.0 + 20.0 / 30.0) *
              log(
                sqrt(pow(0.15, 2) + pow(2 * 0.6, 2)) / sqrt(pow(0.15, 2))
              )
          ),
        ),
        (
          2.0,
          -1.0,
          0.05,
          0.2,
          40.0,
          40.0,
          40.0,
          (2.0 / (2 * Pi)) * (
            calcGeometricFactor(Meters(-1.0), Meters(0.05)) +
              2.0 * log(sqrt(pow(0.2, 2) + pow(2 * 1.0, 2)) / 0.2)
          ),
        ),
      )
      forAll(cases) {
        (
            soilResistivity,
            depthCables,
            diameterCableB,
            distanceOfCables,
            lossesCableA,
            lossesCableB,
            lossesCableC,
            expectedRes,
        ) =>
          val actual =
            calcThermalResistanceToSoilThreeSingleCoreFlatFormationDistance(
              KelvinMetersPerWatt(soilResistivity),
              Meters(depthCables),
              Meters(diameterCableB),
              Meters(distanceOfCables),
              WattsPerMeter(lossesCableA),
              WattsPerMeter(lossesCableB),
              WattsPerMeter(lossesCableC),
            )
          val expectedResult = KelvinMetersPerWatt(expectedRes)
          actual should approximate(expectedResult)
      }
    }
  }
  "calcThermalResistanceToSoilThreeSingleCoreFlatFormationTouching" should {
    "return the expected thermal resistivity for three touching single core cables in flat formation" in {
      val cases = Table(
        ("soilResistivity", "depthCables", "diameterCableB", "expectedRes"),
        (
          1.0,
          -0.8,
          0.04,
          1.0 * (0.475 * log(2 * 40.0) - 0.346),
        ),
        (
          0.7,
          -0.7,
          0.03,
          0.7 * (0.475 * log(2 * (0.7 / 0.015)) - 0.346),
        ),
      )
      forAll(cases) {
        (soilResistivity, depthCables, diameterCableB, expectedRes) =>
          val actual =
            calcThermalResistanceToSoilThreeSingleCoreFlatFormationTouching(
              KelvinMetersPerWatt(soilResistivity),
              Meters(depthCables),
              Meters(diameterCableB),
            )
          actual should approximate(KelvinMetersPerWatt(expectedRes))
      }
    }
    "log a warning if u is smaller than 5 and still return the calculated value" in {
      val actual =
        calcThermalResistanceToSoilThreeSingleCoreFlatFormationTouching(
          KelvinMetersPerWatt(1.0),
          Meters(-0.1),
          Meters(0.04),
        )
      val expected =
        1.0 * (0.475 * log(2 * 5.0) - 0.346)
      actual should approximate(KelvinMetersPerWatt(expected))
    }
  }
  "calcThermalResistanceToSoilThreeSingleCoreTrefoilTouching" should {
    "return the expected thermal resistivity for a trefoil touching formation" in {
      val cases = Table(
        ("soilResistivity", "depthToCenter", "diameterCable", "expectedRes"),
        (
          1.0,
          -0.8,
          0.04,
          (1.5 / Pi) * (log(2 * 40.0) - 0.63),
        ),
        (
          0.7,
          -1.0,
          0.05,
          (0.7 * 1.5 / Pi) * (log(2 * 40.0) - 0.63),
        ),
      )
      forAll(cases) {
        (soilResistivity, depthToCenter, diameterCable, expectedRes) =>
          val actual =
            calcThermalResistanceToSoilThreeSingleCoreTrefoilTouching(
              KelvinMetersPerWatt(soilResistivity),
              Meters(depthToCenter),
              Meters(diameterCable),
            )
          actual should approximate(KelvinMetersPerWatt(expectedRes))
      }
    }
  }
  "calcThermalResistanceToSoilNonUniform" should {
    "return None if fewer than two soil layers are given" in {
      val result = calcThermalResistanceToSoilNonUniform(
        LayoutFormation.FlatDistance,
        Meters(-0.3),
        Meters(0.04),
        Meters(0.1),
        WattsPerMeter(25.0),
        WattsPerMeter(25.0),
        WattsPerMeter(25.0),
        Seq(
          LineSegmentThermalModel.SoilLayerInfo(
            defaultSoilType,
            Meters(0.0),
            Meters(-1.0),
          )
        ),
        temperatureDifference,
      )
      result shouldBe None
    }
    "throw an exception if the cable lies in a third soil layer" in {
      an[IllegalArgumentException] should be thrownBy {
        calcThermalResistanceToSoilNonUniform(
          LayoutFormation.FlatDistance,
          Meters(-1.5),
          Meters(0.04),
          Meters(0.1),
          WattsPerMeter(25.0),
          WattsPerMeter(25.0),
          WattsPerMeter(25.0),
          Seq(
            LineSegmentThermalModel.SoilLayerInfo(
              defaultSoilType,
              Meters(0.0),
              Meters(-0.5),
            ),
            LineSegmentThermalModel.SoilLayerInfo(
              defaultSoilType,
              Meters(-0.5),
              Meters(-1.0),
            ),
          ),
          temperatureDifference,
        )
      }
    }
    "return the self resistance without mutual term for a single cable in the top layer" in {
      val result = calcThermalResistanceToSoilNonUniform(
        LayoutFormation.FlatDistance,
        Meters(-0.3),
        Meters(0.04),
        Meters(0.1),
        WattsPerMeter(0.0),
        WattsPerMeter(0.0),
        WattsPerMeter(0.0),
        Seq(
          LineSegmentThermalModel.SoilLayerInfo(
            defaultSoilType,
            Meters(0.0),
            Meters(-0.5),
          ),
          LineSegmentThermalModel.SoilLayerInfo(
            drySoilType,
            Meters(-0.5),
            Meters(-2.0),
          ),
        ),
        temperatureDifference,
      )
      result should not be None
      val expected = SoilThermalResistanceSingleCable
        .calcThermalResistanceToSoilHorizontalLayerWithin(
          defaultSoilType.getThermalResistivityWet.toSquants,
          drySoilType.getThermalResistivityWet.toSquants,
          Meters(0.2),
          Meters(0.3),
          Meters(0.04),
        )
      // The image-source geometric factor and the Kennelly factor only match
      // up to O(1/u^2), so a looser tolerance applies.
      result.value should approximate(expected)(using KelvinMetersPerWatt(1e-4))
    }
    "add the mutual thermal influence for a flat formation of three cables" in {
      val soilLayers = Seq(
        LineSegmentThermalModel.SoilLayerInfo(
          defaultSoilType,
          Meters(0.0),
          Meters(-0.5),
        ),
        LineSegmentThermalModel.SoilLayerInfo(
          drySoilType,
          Meters(-0.5),
          Meters(-2.0),
        ),
      )
      val commonArgs = (
          formation: LayoutFormation,
          lossesLeading: PowerPerLength,
          lossesMiddle: PowerPerLength,
          lossesLagging: PowerPerLength,
      ) =>
        calcThermalResistanceToSoilNonUniform(
          formation,
          Meters(-0.3),
          Meters(0.04),
          Meters(0.1),
          lossesLeading,
          lossesMiddle,
          lossesLagging,
          soilLayers,
          temperatureDifference,
        )
      val withoutMutual = commonArgs(
        LayoutFormation.TrefoilTouching,
        WattsPerMeter(25.0),
        WattsPerMeter(25.0),
        WattsPerMeter(25.0),
      )
      val withMutual = commonArgs(
        LayoutFormation.FlatDistance,
        WattsPerMeter(25.0),
        WattsPerMeter(25.0),
        WattsPerMeter(25.0),
      )
      withoutMutual should not be None
      withMutual should not be None
      // The flat distance formation additionally contributes a positive
      // mutual thermal influence compared to the formation without one.
      withMutual.value.toKelvinMetersPerWatt should be >
        withoutMutual.value.toKelvinMetersPerWatt
    }
    "return the self resistance of the layer beneath for a cable in the second layer" in {
      val result = calcThermalResistanceToSoilNonUniform(
        LayoutFormation.FlatDistance,
        Meters(-0.8),
        Meters(0.04),
        Meters(0.1),
        WattsPerMeter(0.0),
        WattsPerMeter(0.0),
        WattsPerMeter(0.0),
        Seq(
          LineSegmentThermalModel.SoilLayerInfo(
            drySoilType,
            Meters(0.0),
            Meters(-0.5),
          ),
          LineSegmentThermalModel.SoilLayerInfo(
            defaultSoilType,
            Meters(-0.5),
            Meters(-2.0),
          ),
        ),
        temperatureDifference,
      )
      result should not be None
      val expected = SoilThermalResistanceSingleCable
        .calcThermalResistanceToSoilHorizontalLayerBeneath(
          defaultSoilType.getThermalResistivityWet.toSquants,
          drySoilType.getThermalResistivityWet.toSquants,
          Meters(-0.8),
          Meters(0.04),
          Meters(0.5),
        )
      // The image-source geometric factor and the Kennelly factor only match
      // up to O(1/u^2), so a looser tolerance applies.
      result.value should approximate(expected)(using KelvinMetersPerWatt(1e-4))
    }
  }
  "calcSoilThermalCapacityDryZone" should {
    "return the expected thermal capacity of the soil region for the dry zone model" in {
      val cases = Table(
        ("volumetricHeatCapacity", "depthCable", "cableDiameter", "expected"),
        (
          2.0e6,
          -0.7,
          0.04, {
            val rCable = 0.02
            val k = exp(calcGeometricFactor(Meters(-0.7), Meters(0.04)))
            2.0e6 * Pi * (rCable * rCable * (k * k - 1.0))
          },
        ),
        (
          1.5e6,
          -1.0,
          0.05, {
            val rCable = 0.025
            val k = exp(calcGeometricFactor(Meters(-1.0), Meters(0.05)))
            1.5e6 * Pi * (rCable * rCable * (k * k - 1.0))
          },
        ),
      )
      forAll(cases) {
        (volumetricHeatCapacity, depthCable, cableDiameter, expected) =>
          val actual = calcSoilThermalCapacityDryZone(
            JoulesPerCubicMeterKelvin(volumetricHeatCapacity),
            Meters(depthCable),
            Meters(cableDiameter),
          )
          actual should approximate(JoulesPerMeterKelvin(expected))
      }
    }
  }
  "calcThermalCapacityRectangular" should {
    "return the expected thermal capacity of a rectangular area" in {
      val actual = calcThermalCapacityRectangular(
        JoulesPerCubicMeterKelvin(1.5e6),
        Meters(0.5),
        Meters(0.3),
      )
      actual should approximate(JoulesPerMeterKelvin(1.5e6 * 0.5 * 0.3))
    }
  }
  "calcCableBedT4OuterCorrection" should {
    "return the expected outer-region T4 correction for a cable bed" in {
      val cases = Table(
        (
          "soilResistivity",
          "bedResistivity",
          "bedCenterDepth",
          "bedRadius",
          "lossWeightFactor",
          "expected",
        ),
        (
          2.0,
          1.0,
          0.8,
          0.2,
          3.0, {
            val ratio = 0.8 / 0.2
            (2.0 - 1.0) / (2 * Pi) * 3.0 *
              log(ratio + sqrt(pow(ratio, 2) - 1))
          },
        ),
        (
          1.5,
          1.0,
          0.6,
          0.15,
          2.5, {
            val ratio = 0.6 / 0.15
            (1.5 - 1.0) / (2 * Pi) * 2.5 *
              log(ratio + sqrt(pow(ratio, 2) - 1))
          },
        ),
      )
      forAll(cases) {
        (
            soilResistivity,
            bedResistivity,
            bedCenterDepth,
            bedRadius,
            lossWeightFactor,
            expected,
        ) =>
          val actual = calcCableBedT4OuterCorrection(
            KelvinMetersPerWatt(soilResistivity),
            KelvinMetersPerWatt(bedResistivity),
            Meters(bedCenterDepth),
            Meters(bedRadius),
            lossWeightFactor,
          )
          actual should approximate(KelvinMetersPerWatt(expected))
      }
    }
  }
  "calcCableBedT4Split" should {
    "split the total external thermal resistance into a bedding-region and an outer-soil-region part" in {
      val baseT4 = KelvinMetersPerWatt(1.0)
      val bedResistivity = KelvinMetersPerWatt(1.0)
      val soilResistivity = KelvinMetersPerWatt(2.0)
      val bedCenterDepth = Meters(0.8)
      val bedRadius = Meters(0.2)
      val lossWeightFactor = 3.0
      val ratio = 0.8 / 0.2
      val outerShare =
        (lossWeightFactor / (2 * Pi)) * log(ratio + sqrt(pow(ratio, 2) - 1))
      val (t4Bed, t4Soil) = calcCableBedT4Split(
        baseT4,
        bedResistivity,
        soilResistivity,
        bedCenterDepth,
        bedRadius,
        lossWeightFactor,
      )
      t4Soil should approximate(KelvinMetersPerWatt(2.0 * outerShare))
      t4Bed should approximate(
        KelvinMetersPerWatt(1.0 - 1.0 * outerShare)
      )
    }
  }
  "calcSoilModelOuterRadius" should {
    "return the expected resistance-matched outer radius" in {
      val cases = Table(
        ("depth", "innerRadius", "expected"),
        (0.8, 0.2, 0.8 + sqrt(pow(0.8, 2) - pow(0.2, 2))),
        (1.0, 0.05, 1.0 + sqrt(pow(1.0, 2) - pow(0.05, 2))),
      )
      forAll(cases) { (depth, innerRadius, expected) =>
        val actual = calcSoilModelOuterRadius(
          Meters(depth),
          Meters(innerRadius),
        )
        actual should approximate(Meters(expected))
      }
    }
  }
  "calcSoilThermalCapacity" should {
    "return the expected thermal capacity of the outer soil region" in {
      val depth = Meters(0.8)
      val innerRadius = Meters(0.2)
      val actual = calcSoilThermalCapacity(
        JoulesPerCubicMeterKelvin(2.0e6),
        depth,
        innerRadius,
      )
      val outerRadius = calcSoilModelOuterRadius(depth, innerRadius)
      val expected = 2.0e6 *
        Pi * (pow(outerRadius.toMeters, 2) - pow(innerRadius.toMeters, 2))
      actual should approximate(JoulesPerMeterKelvin(expected))
    }
  }
  "calcCableBedEnvironmentalCells" should {
    "return five cells with logarithmic radius distribution, split resistance and correct capacities" in {
      val cableOuterRadius = Meters(0.02)
      val bedRadius = Meters(0.2)
      val soilOuterRadius = Meters(0.5)
      val bedResistance = KelvinMetersPerWatt(1.0)
      val soilResistance = KelvinMetersPerWatt(2.0)
      val bedHeatCapacity = JoulesPerCubicMeterKelvin(2.0e6)
      val soilHeatCapacity = JoulesPerCubicMeterKelvin(1.5e6)
      val cells = calcCableBedEnvironmentalCells(
        bedResistance,
        soilResistance,
        cableOuterRadius,
        bedRadius,
        soilOuterRadius,
        bedHeatCapacity,
        soilHeatCapacity,
      )
      cells should have size 5
      val (bedCells, soilCells) = cells.splitAt(2)
      bedCells.foreach { cell =>
        cell.resistance should approximate(KelvinMetersPerWatt(0.5))
      }
      soilCells.foreach { cell =>
        cell.resistance should approximate(KelvinMetersPerWatt(2.0 / 3.0))
      }
      def cellCapacity(
          index: Int,
          count: Int,
          inner: Double,
          outer: Double,
          heatCapacity: Double,
      ): Double = {
        val cellInner = inner * pow(outer / inner, index.toDouble / count)
        val cellOuter = inner * pow(
          outer / inner,
          (index + 1).toDouble / count,
        )
        Pi * (pow(cellOuter, 2) - pow(cellInner, 2)) * heatCapacity
      }
      bedCells.zipWithIndex.foreach { (cell, index) =>
        cell.thermalCapacity should approximate(
          JoulesPerMeterKelvin(cellCapacity(index, 2, 0.02, 0.2, 2.0e6))
        )
      }
      soilCells.zipWithIndex.foreach { (cell, index) =>
        cell.thermalCapacity should approximate(
          JoulesPerMeterKelvin(cellCapacity(index, 3, 0.2, 0.5, 1.5e6))
        )
      }
    }
    "throw an exception if the radii do not satisfy cable < bed < soil" in {
      an[IllegalArgumentException] should be thrownBy {
        calcCableBedEnvironmentalCells(
          KelvinMetersPerWatt(1.0),
          KelvinMetersPerWatt(2.0),
          Meters(0.2),
          Meters(0.1),
          Meters(0.5),
          JoulesPerCubicMeterKelvin(2.0e6),
          JoulesPerCubicMeterKelvin(1.5e6),
        )
      }
    }
    "throw an exception if a thermal resistance is not positive" in {
      an[IllegalArgumentException] should be thrownBy {
        calcCableBedEnvironmentalCells(
          KelvinMetersPerWatt(0.0),
          KelvinMetersPerWatt(2.0),
          Meters(0.02),
          Meters(0.2),
          Meters(0.5),
          JoulesPerCubicMeterKelvin(2.0e6),
          JoulesPerCubicMeterKelvin(1.5e6),
        )
      }
    }
  }
  "calcCableBedLossWeightFactor" should {
    "return the ratio of total losses to middle cable losses for a flat distance formation" in {
      val factor = calcCableBedLossWeightFactor(
        LayoutFormation.FlatDistance,
        WattsPerMeter(10.0),
        WattsPerMeter(20.0),
        WattsPerMeter(30.0),
      )
      factor should be(3.0 +- 1e-10)
    }
    "return 3.0 for all other layout formations" in {
      Seq(
        LayoutFormation.FlatTouching,
        LayoutFormation.TrefoilTouching,
        LayoutFormation.TrefoilNotTouching,
      ).foreach { formation =>
        val factor = calcCableBedLossWeightFactor(
          formation,
          WattsPerMeter(10.0),
          WattsPerMeter(20.0),
          WattsPerMeter(30.0),
        )
        factor should be(3.0 +- 1e-10)
      }
    }
  }
}
