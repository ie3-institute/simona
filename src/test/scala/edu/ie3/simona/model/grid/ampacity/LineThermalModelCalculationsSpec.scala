/*
 * © 2026. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.model.grid.ampacity

import edu.ie3.datamodel.models.input.SoilType
import edu.ie3.datamodel.models.input.connector.`type`.CableMaterial
import edu.ie3.simona.model.grid.ampacity.CableLossCalculations.*
import edu.ie3.simona.model.grid.ampacity.LineThermalModelCalculations.*
import edu.ie3.simona.model.grid.ampacity.RCNetworkCalculations.*
import edu.ie3.simona.model.grid.ampacity.SoilThermalResistanceCableGroup.*
import edu.ie3.simona.model.grid.ampacity.SoilThermalResistanceCalculations.*
import edu.ie3.simona.model.grid.ampacity.SoilThermalResistanceSingleCable.*
import edu.ie3.simona.model.grid.ampacity.SoilTypeExtensions.*
import edu.ie3.simona.test.common.input.LineSegmentThermalModelInputData
import edu.ie3.simona.test.common.{DefaultTestData, UnitSpec}
import edu.ie3.util.quantities.PowerSystemUnits.{
  JOULE_PER_CUBIC_METRE_KELVIN,
  KELVIN_METRE_PER_WATT,
}
import edu.ie3.util.quantities.electro.{OhmsPerMeter, SpecificResistance}
import edu.ie3.util.quantities.energy.{PowerPerLength, WattsPerMeter}
import edu.ie3.util.quantities.thermal.*
import edu.ie3.util.scala.quantities.QuantityConversionUtils.*
import edu.ie3.util.scala.quantities.SquantsUtils.RichSpecificCapacitance
import squants.electro.{Kilovolts, OhmMeters, Volts}
import squants.space.Millimeters
import squants.thermal.{Celsius, Temperature}
import squants.{Amperes, Meters}
import tech.units.indriya.quantity.Quantities
import tech.units.indriya.unit.Units.CELSIUS

import java.util.UUID
import scala.math.sqrt

class LineThermalModelCalculationsSpec
    extends UnitSpec
    with LineSegmentThermalModelInputData
    with DefaultTestData {

  implicit val resistanceTolerance: ThermalResistivity = KelvinMetersPerWatt(
    1e-10
  )
  implicit val electricResistancePerLengthTolerance: SpecificResistance =
    OhmsPerMeter(1e-10)
  implicit val powerPerLengthTolerance: PowerPerLength = WattsPerMeter(1e-7)
  implicit val tolerance: Double = 1e-6
  implicit val thermalCapacitanceTolerance: VolumetricHeatCapacity =
    JoulesPerCubicMeterKelvin(1e-10)
  implicit val thermalCapacitancePerLengthTolerance: ThermalCapacityPerLength =
    JoulesPerMeterKelvin(1e-10)
  implicit val temperatureTolerance: Temperature = Celsius(1e-3)

  "A LineThermalModelCalculations" should {

    "calculate correctly the lay factor of the screen layer" in {
      val cases = Table(
        (
          "innerDiameterMm",
          "wireDiameterMm",
          "lengthOfLayMm",
          "expected",
        ),
        // CIGRÉ screen: 36.8mm inner, 0.9mm wire, 240mm lay -> sqrt(1 + ((0.0377*Pi)^2)/(0.24^2))
        (36.8, 0.9, 240.0, 1.1151386),
        // No screen layer
        (0.0, 0.0, 0.0, 1.0),
      )

      forAll(cases) {
        (
            innerDiameterMm,
            wireDiameterMm,
            lengthOfLayMm,
            expected,
        ) =>
          val layer =
            if innerDiameterMm == 0.0 then None
            else
              Some(
                ScreenLayer(
                  CableMaterial.COPPER,
                  Millimeters(innerDiameterMm),
                  Millimeters(innerDiameterMm),
                  KelvinMetersPerWatt(0.0),
                  JoulesPerCubicMeterKelvin(0.0),
                  None,
                  56,
                  Millimeters(wireDiameterMm),
                  Some(Millimeters(lengthOfLayMm)),
                  OhmMeters(0.0),
                )
              )

          val actual = calcLayFactor(layer)

          actual should approximate(expected)
      }
    }

    "calculate the lay factor with a missing length of lay using the default" in {
      val screenLayer = ScreenLayer(
        CableMaterial.COPPER,
        Millimeters(36.8),
        Millimeters(36.8),
        KelvinMetersPerWatt(0.0),
        JoulesPerCubicMeterKelvin(0.0),
        None,
        56,
        Millimeters(0.9),
        None,
        OhmMeters(0.0),
      )

      val actual = calcLayFactor(Some(screenLayer))

      actual should approximate(1.0)
    }

    "return all correct thermal resistance for cable shells" in {

      val cases = Table(
        (
          "specificThermalResistivity",
          "innerRadius",
          "outerRadius",
          "thermalResistance",
        ),
        (
          3.5,
          0.0205 / 2,
          0.0205 / 2 + 0.0034 + 0.0008 + 0.00065,
          0.21580767835674133,
        ), // Anders Cable No 1 T1 (should be 0.214)
        (
          5.0,
          0.0314 / 2,
          0.0314 / 2 + 0.0022,
          0.10435789657723259,
        ), // Anders Cable No 1 T3
        (
          6.0,
          0.04145 / 2,
          0.04145 / 2 + 0.01283,
          0.46012825568418825,
        ), // Anders Cable No 3 T1
        (
          2.5,
          0.0184 / 2,
          0.0194 / 2,
          0.02105715448,
        ), // CIGRÉ Working Group B1.56, “Power cable rating examples for calculation tool verification, TB 880, p 202 T1_SC
        (
          3.5,
          0.0194 / 2,
          0.0348 / 2,
          0.3255045049,
        ), // CIGRÉ Working Group B1.56, “Power cable rating examples for calculation tool verification, TB 880, p 202 T1_I
        (
          2.5,
          0.0348 / 2,
          0.0358 / 2,
          0.011272350425,
        ), // CIGRÉ Working Group B1.56, “Power cable rating examples for calculation tool verification, TB 880, p 202 T1_SI
        (
          6.0,
          0.0358 / 2,
          0.0368 / 2,
          0.02630826604,
        ), // CIGRÉ Working Group B1.56, “Power cable rating examples for calculation tool verification, TB 880, p 202 T1_UWBT
        (
          6.0,
          0.0386 / 2,
          0.0392 / 2,
          0.014729284181,
        ), // CIGRÉ Working Group B1.56, “Power cable rating examples for calculation tool verification, TB 880, p 203 T3_TOSW
        (
          3.5,
          0.0392 / 2,
          0.0436 / 2,
          0.05925838476,
        ), // CIGRÉ Working Group B1.56, “Power cable rating examples for calculation tool verification, TB 880, p 203 T3_OC
        (
          2.5,
          0.0436 / 2,
          0.044 / 2,
          0.003633699755,
        ), // CIGRÉ Working Group B1.56, “Power cable rating examples for calculation tool verification, TB 880, p 203 T3_OC_SC
      )

      forAll(cases) {
        (
            specificThermalResistivity,
            innerRadius,
            outerRadius,
            thermalResistance,
        ) =>
          val specTherRes = KelvinMetersPerWatt(specificThermalResistivity)
          val inRadius = Meters(innerRadius)
          val outRadius = Meters(outerRadius)
          val expectedThermalResistance = KelvinMetersPerWatt(thermalResistance)

          val actual =
            calcThermalResistanceCableShells(specTherRes, inRadius, outRadius)

          actual should approximate(expectedThermalResistance)
      }
    }

    "calculate correctly the thermal capacity of cylindrical layers" in {
      val cases = Table(
        (
          "specificThermalCapacity",
          "innerDiameter",
          "outerDiameter",
          "expectedThermalCapacitance",
        ),
        (1000.0, 0.01, 0.02, 0.2356194490192345),
        (2000.0, 0.0, 0.01, 0.15707963267948966), // small inner diameter
        (1500.0, 0.02, 0.03, 0.5890486225480862),
      )

      forAll(cases) {
        (
            specificThermalCapacity,
            innerDiameter,
            outerDiameter,
            expectedThermalCapacitance,
        ) =>
          val specThermalCap =
            JoulesPerCubicMeterKelvin(specificThermalCapacity)
          val innerDia = Meters(innerDiameter)
          val outerDia = Meters(outerDiameter)
          val expectedCapacitance =
            JoulesPerMeterKelvin(expectedThermalCapacitance)

          val actual = calcThermalCapacityCylindrical(
            specThermalCap,
            innerDia,
            outerDia,
          )

          actual should approximate(expectedCapacitance)
      }
    }

    "calculate correctly the thermal capacity of rectangular layers" in {
      val actual = calcThermalCapacityRectangular(
        JoulesPerCubicMeterKelvin(1.5e6),
        Meters(0.6),
        Meters(0.4),
      )

      actual should approximate(JoulesPerMeterKelvin(360000))
    }

    "calculate correctly the cable bed equivalent radius" in {
      val cases = Table(
        ("width", "height", "expected"),
        (0.6, 0.4, 0.2538213697753768),
        (1.0, 1.0, 0.5496631897919626),
        (0.5, 1.0, 0.3412383400401008),
      ) // TODO DF check values

      forAll(cases) { (width, height, expected) =>
        val actual = calcCableBedEquivalentRadius(
          Meters(width),
          Meters(height),
        )
        actual.toMeters should approximate(expected)
      }
    }

    "reject cable bed equivalent radius for aspect ratio >= 3" in {
      an[IllegalArgumentException] should be thrownBy {
        calcCableBedEquivalentRadius(Meters(1.0), Meters(3.0))
      }
      an[IllegalArgumentException] should be thrownBy {
        calcCableBedEquivalentRadius(Meters(3.0), Meters(1.0))
      }
    }

    "calculate correctly the cable bed T4 outer correction" in {
      val cases = Table(
        (
          "soilResistivity",
          "bedResistivity",
          "bedCenterDepth",
          "bedRadius",
          "lossWeightFactor",
          "expected",
        ),
        (1.0, 1.0, 1.0, 0.2, 3.0, 0.0),
        (2.5, 1.0, 1.0, 0.2, 3.0, 1.6418332435998053),
        (0.5, 1.0, 1.0, 0.2, 3.0, -0.5472777478666018),
        (2.5, 1.0, 1.0, 0.2, 2.5, 1.3681943696665044),
      ) // TODO DF check values

      forAll(cases) {
        (
            soilResistivity,
            bedResistivity,
            bedCenterDepth,
            bedRadius,
            lossWeightFactor,
            expected,
        ) =>
          val soilRes = KelvinMetersPerWatt(soilResistivity)
          val bedRes = KelvinMetersPerWatt(bedResistivity)
          val depth = Meters(bedCenterDepth)
          val radius = Meters(bedRadius)
          val expectedCorrection = KelvinMetersPerWatt(expected)

          val actual = calcCableBedT4OuterCorrection(
            soilRes,
            bedRes,
            depth,
            radius,
            lossWeightFactor,
          )

          actual should approximate(expectedCorrection)
      }
    }

    "calculate correctly the Van-Wormer-Coefficient for long-duration transients" in {
      val cases = Table(
        (
          "diameterDielectric",
          "diameterConductor",
          "expectedCoefficient",
        ),
        (0.04, 0.02, 0.3880141871111484),
        (0.1, 0.05, 0.3880141871111484),
        (0.1, 0.01, 0.20704623085061577), // large diameter ratio
        (0.1, 0.1001, 0.5001665833820539), // small diameter ratio
      )

      forAll(cases) {
        (
            diameterDielectric,
            diameterConductor,
            expectedCoefficient,
        ) =>
          val diamDielectric = Meters(diameterDielectric)
          val diamConductor = Meters(diameterConductor)

          val actual = vanWormerCoefficientLongDurationTransients(
            diamDielectric,
            diamConductor,
          )

          actual should approximate(expectedCoefficient)
      }
    }

    "calculate correctly the Van-Wormer-Coefficient for short-duration transients" in {
      val cases = Table(
        (
          "diameterDielectric",
          "diameterConductor",
          "expectedCoefficient",
        ),
        (0.04, 0.02, 0.4426950408889634),
        (0.1, 0.05, 0.4426950408889634),
        (0.1, 0.01, 0.32318337079214066), // large diameter ratio
        (0.1, 0.1001, 0.5000832916929312), // small diameter ratio
      )

      forAll(cases) {
        (
            diameterDielectric,
            diameterConductor,
            expectedCoefficient,
        ) =>
          val diamDielectric = Meters(diameterDielectric)
          val diamConductor = Meters(diameterConductor)

          val actual = vanWormerCoefficientShortTermDurationTransients(
            diamConductor,
            diamDielectric,
          )

          actual should approximate(expectedCoefficient)
      }
    }

    "calculate correctly the geometric factor for the Kennelly method" in {

      val cases = Table(
        (
          "depthCable",
          "cableDiameter",
          "expectedResult",
        ),
        (-1.0, 1.0, 1.31695789692),
        (-1.0, 0.0358, 4.716021634569044),
        (-0.7, 0.044, 4.15293803195116),
        (-0.1, 0.01, 3.6882538673612966), // small depth
        (-2.0, 0.01, 6.6846101651642655), // large diameter ratio
      )

      forAll(cases) {
        (
            depthCable,
            cableDiameter,
            expectedResult,
        ) =>

          val depth = Meters(depthCable)
          val cableDia = Meters(cableDiameter)

          val actual = calcGeometricFactor(depth, cableDia)

          actual should approximate(expectedResult)
      }
    }
  }

  "return all correct thermal resistance for T4 / soil for a single buried cable (e.g. three core cable, or cable in ducts)" in {
    val cases = Table(
      (
        "specificThermalResistivity",
        "depthCable",
        "cableDiameter",
        "thermalResistance",
      ),
      (
        1.0,
        -1.0,
        0.0729,
        0.6373564504421266,
      ), // Anders 1997 Cable No 2 T4 p. 215
      (
        1.0,
        -1.0,
        0.055,
        0.6822220147,
      ), // CIGRÉ Working Group B1.56, “Power cable rating examples for calculation tool verification, TB 880, p 323
    )

    forAll(cases) {
      (
          specificThermalResistivity,
          depthCable,
          cableDiameter,
          thermalResistance,
      ) =>
        val specTherRes = KelvinMetersPerWatt(specificThermalResistivity)
        val depth = Meters(depthCable)
        val cableDia = Meters(cableDiameter)
        val expectedThermalResistance = KelvinMetersPerWatt(thermalResistance)

        val actual =
          calcThermalResistanceToSoilSingleCable(specTherRes, depth, cableDia)

        actual should approximate(expectedThermalResistance)
    }
  }

  "return the correct two-layer soil thermal resistance for a cable with a dry zone" in {
    val depthCable = Meters(-1.0)
    val cableDiameter = Millimeters(43.6)

    val cases = Table(
      ("losses", "expected"),
      (100.0, 1.5730026999220272),
      (200.0, 1.6855026999220273),
    )

    forAll(cases) { (losses, expected) =>
      val actual = calcThermalResistanceToSoilDryZone(
        defaultSoilType,
        depthCable,
        cableDiameter,
        WattsPerMeter(losses),
      )

      actual should approximate(KelvinMetersPerWatt(expected))
    }
  }

  "return the uniform soil resistance as the dry zone resistance if wet and dry resistivities are equal" in {
    val equalResistivitySoil = new SoilType(
      UUID.randomUUID(),
      "equalSoil",
      Quantities.getQuantity(1.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1000000.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val depthCable = Meters(-0.6)
    val cableDiameter = Meters(0.0526)
    val losses = WattsPerMeter(100.0)

    val dryZoneResult = calcThermalResistanceToSoilDryZone(
      equalResistivitySoil,
      depthCable,
      cableDiameter,
      losses,
    )
    val homogeneousResult = calcThermalResistanceToSoilSingleCable(
      KelvinMetersPerWatt(1.0),
      depthCable,
      cableDiameter,
    )

    dryZoneResult should approximate(homogeneousResult)
  }

  "throw an exception for a non-positive dry zone loss" in {
    an[IllegalArgumentException] should be thrownBy {
      calcThermalResistanceToSoilDryZone(
        defaultSoilType,
        Meters(-1.0),
        Millimeters(43.6),
        WattsPerMeter(0.0),
      )
    }
  }

  "throw an exception from the non-uniform soil T4 when the cable lies in a third layer" in {
    val topSoilType = new SoilType(
      UUID.randomUUID(),
      "topSoil",
      Quantities.getQuantity(1.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(2.5, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val secondSoilType = new SoilType(
      UUID.randomUUID(),
      "secondSoil",
      Quantities.getQuantity(2.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.5, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val thirdSoilType = new SoilType(
      UUID.randomUUID(),
      "thirdSoil",
      Quantities.getQuantity(3.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(2.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val soilLayers = Seq(
      LineSegmentThermalModel.SoilLayerInfo(
        topSoilType,
        Meters(0.0),
        Meters(-0.4),
      ),
      LineSegmentThermalModel.SoilLayerInfo(
        secondSoilType,
        Meters(-0.4),
        Meters(-0.6),
      ),
      LineSegmentThermalModel.SoilLayerInfo(
        thirdSoilType,
        Meters(-0.6),
        Meters(-2.0),
      ),
    )
    val temperatureDifference = Quantities.getQuantity(20.0, CELSIUS)
    an[IllegalArgumentException] should be thrownBy {
      calcThermalResistanceToSoilNonUniform(
        LayoutFormation.FlatDistance,
        Meters(-0.8),
        Meters(0.044),
        Meters(0.098),
        WattsPerMeter(30.0),
        WattsPerMeter(33.59),
        WattsPerMeter(31.0),
        soilLayers,
        temperatureDifference,
      )
    }
  }
  "return all correct thermal resistance for T4 / soil for three single core cables in flat formation" in {

    val cases = Table(
      (
        "specificThermalResistivitySoil",
        "depthCables",
        "diameterCableB",
        "distanceOfCables",
        "lossesCableA",
        "lossesCableB",
        "lossesCableC",
        "expectedRes",
      ),
      (1.0, -1.0, 0.098, 0.5, 47.0866497321, 47.5422569285, 46.8820830331,
        1.0358516741), // CIGRÉ Working Group B1.56, "Power cable rating examples for calculation tool verification", TB 880, p 161 T4
      (1.0, -1.0, 0.0358, 0.0358, 31.0, 33.59, 31.0,
        1.9324332635), // Anders 2005 p. 310-311
    )

    forAll(cases) {
      (
          specificThermalResistivity,
          depthCables,
          diameterCableB,
          distanceOfCables,
          lossesCableA,
          lossesCableB,
          lossesCableC,
          expectedRes,
      ) =>
        val specTherRes = KelvinMetersPerWatt(specificThermalResistivity)
        val depth = Meters(depthCables)
        val diameterB = Meters(diameterCableB)
        val distance = Meters(distanceOfCables)
        val lossA = WattsPerMeter(lossesCableA)
        val lossB = WattsPerMeter(lossesCableB)
        val lossC = WattsPerMeter(lossesCableC)
        val expectedThermalResistance = KelvinMetersPerWatt(expectedRes)

        val actual =
          calcThermalResistanceToSoilThreeSingleCoreFlatFormationDistance(
            specTherRes,
            depth,
            diameterB,
            distance,
            lossA,
            lossB,
            lossC,
          )

        actual should approximate(expectedThermalResistance)
    }
  }

  "return correct thermal resistance for three single-core cables in flat-touching formation" in {
    val actual = SoilThermalResistanceCalculations
      .calcThermalResistanceToSoilThreeSingleCoreFlatFormationTouching(
        KelvinMetersPerWatt(1.0),
        Meters(-1.0),
        Meters(0.044),
      )

    actual should approximate(
      KelvinMetersPerWatt(1.7961835029372892)
    ) // TODO DF add reference, Anders?
  }

  "return all correct thermal resistance for T4 / soil for three single core cables in trefoil touching formation" in {

    val cases = Table(
      (
        "specificThermalResistivitySoil",
        "depthCables",
        "diameterCable",
        "result",
      ),
      (
        1.0,
        -1.0,
        0.044,
        1.8524966955,
      ), // CIGRÉ Working Group B1.56, "Power cable rating examples for calculation tool verification, TB 880, p 161 T4
    )

    forAll(cases) {
      (
          specificThermalResistivity,
          depthCables,
          diameterCable,
          expectedRes,
      ) =>
        val specTherRes = KelvinMetersPerWatt(specificThermalResistivity)
        val depth = Meters(depthCables)
        val diameter = Meters(diameterCable)
        val expectedThermalResistance = KelvinMetersPerWatt(expectedRes)

        val actual = calcThermalResistanceToSoilThreeSingleCoreTrefoilTouching(
          specTherRes,
          depth,
          diameter,
        )

        actual should approximate(expectedThermalResistance)
    }
  }

  "test " in {

    val expected = Celsius(90.54602851242295) // S. 205 CIGRE
    val tick = 972000L

    val groundTemp = Celsius(20)

    val startingState =
      LineSegmentThermalModel.initState(
        cigreT880LandCable33kVCableSetup,
        cigreLandCable33kVLineSegmentThermalModel,
        groundTemp,
      )

    val current = Amperes(537.46)

    val actual =
      createAndCalcRCNetworkMvCableShortDuration(
        tick,
        startingState,
        current,
        groundTemp,
      )

    actual.currentLineTemp1 should approximate(expected)
  }

  "use the current cable voltage for dielectric losses in the RC network" in {
    val tick = 972000L
    val groundTemperature = Celsius(20)
    val initialState = LineSegmentThermalModel.initState(
      cigreT880LandCable33kVCableSetup,
      cigreLandCable33kVLineSegmentThermalModel,
      groundTemperature,
    )
    val expected = Celsius(20.94639208923625)

    val temperatureAtNominalVoltage =
      createAndCalcRCNetworkMvCableShortDuration(
        tick,
        initialState.copy(currentVoltage = Kilovolts(33)),
        Amperes(0),
        groundTemperature,
      )
    val temperatureAtDoubleVoltage =
      createAndCalcRCNetworkMvCableShortDuration(
        tick,
        initialState.copy(currentVoltage = Kilovolts(66)),
        Amperes(0),
        groundTemperature,
      )

    temperatureAtDoubleVoltage.currentLineTemp1 should be >
      temperatureAtNominalVoltage.currentLineTemp1

    temperatureAtDoubleVoltage.currentLineTemp1 should approximate(expected)
  }

  "allocate cable-bed environmental cells by material and volume" in { // TODO DF needs to be reviewed
    val cableRadius = Meters(0.05)
    val bedRadius = Meters(0.25)
    val soilOuterRadius = Meters(1.5)
    val bedResistance = KelvinMetersPerWatt(0.4)
    val soilResistance = KelvinMetersPerWatt(0.9)
    val bedHeatCapacity = JoulesPerCubicMeterKelvin(1.5e6)
    val soilHeatCapacity = JoulesPerCubicMeterKelvin(2.0e6)

    val cells = calcCableBedEnvironmentalCells(
      bedResistance,
      soilResistance,
      cableRadius,
      bedRadius,
      soilOuterRadius,
      bedHeatCapacity,
      soilHeatCapacity,
    )

    cells should have size 5
    cells
      .take(2)
      .map(_.resistance.toKelvinMetersPerWatt)
      .sum should approximate(
      bedResistance.toKelvinMetersPerWatt
    )
    cells
      .drop(2)
      .map(_.resistance.toKelvinMetersPerWatt)
      .sum should approximate(
      soilResistance.toKelvinMetersPerWatt
    )
    cells
      .take(2)
      .map(_.thermalCapacity.toJoulesPerMeterKelvin)
      .sum should approximate(
      math.Pi * (bedRadius.toMeters * bedRadius.toMeters - cableRadius.toMeters * cableRadius.toMeters) * bedHeatCapacity.toJoulesPerCubicMeterKelvin
    )
    cells
      .drop(2)
      .map(_.thermalCapacity.toJoulesPerMeterKelvin)
      .sum should approximate(
      math.Pi * (soilOuterRadius.toMeters * soilOuterRadius.toMeters - bedRadius.toMeters * bedRadius.toMeters) * soilHeatCapacity.toJoulesPerCubicMeterKelvin
    )
  }

  "preserve stationary T4 temperatures when bedding and outer soil match" in { // TODO DF needs to be reviewed
    val tick = 100000000L
    val laterTick = tick * 2
    val groundTemperature = Celsius(20)
    val bed = LineSegmentThermalModel.CableBed(
      Meters(0.6),
      Meters(0.4),
      defaultSoilType,
    )
    val modelWithoutBed = cigreLandCable33kVLineSegmentThermalModel.copy(
      cableBed = None
    )
    val modelWithBed = modelWithoutBed.copy(cableBed = Some(bed))
    val stateWithoutBed = LineSegmentThermalModel.initState(
      cigreT880LandCable33kVCableSetup,
      modelWithoutBed,
      groundTemperature,
    )
    val stateWithBed = LineSegmentThermalModel.initState(
      cigreT880LandCable33kVCableSetup,
      modelWithBed,
      groundTemperature,
    )

    val temperatureWithoutBed = createAndCalcRCNetworkMvCableShortDuration(
      tick,
      stateWithoutBed,
      Amperes(537.46),
      groundTemperature,
    )
    val temperatureWithBed = createAndCalcRCNetworkMvCableShortDuration(
      tick,
      stateWithBed,
      Amperes(537.46),
      groundTemperature,
    )
    val laterTemperatureWithBed = createAndCalcRCNetworkMvCableShortDuration(
      laterTick,
      stateWithBed,
      Amperes(537.46),
      groundTemperature,
    )

    temperatureWithBed.currentLineTemp5 should approximate(
      temperatureWithoutBed.currentLineTemp5
    )
    val temperaturesAtTick = Seq(
      temperatureWithBed.currentLineTemp1,
      temperatureWithBed.currentLineTemp2,
      temperatureWithBed.currentLineTemp3,
      temperatureWithBed.currentLineTemp4,
      temperatureWithBed.currentLineTemp5,
      temperatureWithBed.currentLineTemp6,
      temperatureWithBed.currentLineTemp7,
      temperatureWithBed.currentLineTemp8,
      temperatureWithBed.currentLineTemp9,
      temperatureWithBed.currentLineTemp10,
    )
    val temperaturesAtLaterTick = Seq(
      laterTemperatureWithBed.currentLineTemp1,
      laterTemperatureWithBed.currentLineTemp2,
      laterTemperatureWithBed.currentLineTemp3,
      laterTemperatureWithBed.currentLineTemp4,
      laterTemperatureWithBed.currentLineTemp5,
      laterTemperatureWithBed.currentLineTemp6,
      laterTemperatureWithBed.currentLineTemp7,
      laterTemperatureWithBed.currentLineTemp8,
      laterTemperatureWithBed.currentLineTemp9,
      laterTemperatureWithBed.currentLineTemp10,
    )
    temperaturesAtTick.zip(temperaturesAtLaterTick).foreach {
      case (temperature, laterTemperature) =>
        laterTemperature should approximate(temperature)
    }
    Seq(
      temperatureWithBed.currentLineTemp6,
      temperatureWithBed.currentLineTemp7,
      temperatureWithBed.currentLineTemp8,
      temperatureWithBed.currentLineTemp9,
      temperatureWithBed.currentLineTemp10,
    ).foreach(_ should not be Celsius(0))
  }

  "match the independent T4 resistance in the stationary cable-bed network" in { // TODO DF needs to be reviewed
    val tick = 100000000L
    val groundTemperature = Celsius(20)
    val current = Amperes(537.46)
    val bed = LineSegmentThermalModel.CableBed(
      Meters(0.6),
      Meters(0.4),
      defaultSoilType,
    )
    val modelWithBed =
      cigreLandCable33kVLineSegmentThermalModel.copy(cableBed = Some(bed))
    val stateWithBed = LineSegmentThermalModel.initState(
      cigreT880LandCable33kVCableSetup,
      modelWithBed,
      groundTemperature,
    )
    val cableSetup = cigreT880LandCable33kVCableSetup
    val cableOuterDiameter =
      cableSetup.layersJackElements.map(_.outerDiameter).maxOption match {
        case Some(diameter) => diameter
        case None =>
          fail("Jack layer expected for environmental resistance calculation")
      }
    val screenLayer = cableSetup.screenLayer match {
      case Some(layer) => layer
      case None => fail("Screen layer expected for sheath loss calculation")
    }

    val stationary = createAndCalcRCNetworkMvCableShortDuration(
      tick,
      stateWithBed,
      current,
      groundTemperature,
    )

    val temperatureDifference = Quantities.getQuantity(
      (stateWithBed.lineTemperatures.currentLineTemp5 - groundTemperature).toCelsiusDegrees,
      CELSIUS,
    )
    val soilResistivity =
      defaultSoilType.currentThermalResistivity(temperatureDifference).toSquants
    val bedResistivity =
      bed.soilType.currentThermalResistivity(temperatureDifference).toSquants
    val bedRadius = calcCableBedEquivalentRadius(bed.width, bed.height)
    val bedCenterDepth =
      Meters(-cigreLandCable33kVLineSegmentThermalModel.depthCables.toMeters)
    val t4Base = calcThermalResistanceToSoilThreeSingleCoreTrefoilTouching(
      bedResistivity,
      cigreLandCable33kVLineSegmentThermalModel.depthCables,
      cableOuterDiameter,
    )
    val (bedResistance, soilResistance) = calcCableBedT4Split(
      t4Base,
      bedResistivity,
      soilResistivity,
      bedCenterDepth,
      bedRadius,
      3.0,
    )
    val cableOuterRadius = cableOuterDiameter / 2d
    val soilOuterRadius = calcSoilModelOuterRadius(bedCenterDepth, bedRadius)
    val cells = calcCableBedEnvironmentalCells(
      bedResistance,
      soilResistance,
      cableOuterRadius,
      bedRadius,
      soilOuterRadius,
      bed.soilType.getVolumetricHeatCapacity.toSquantsJoulePerCubicMeterKelvin,
      defaultSoilType.getVolumetricHeatCapacity.toSquantsJoulePerCubicMeterKelvin,
    )

    val phaseToGroundVoltage =
      Volts(stateWithBed.currentVoltage.toVolts / sqrt(3))
    val acResistance = calcAcResistance(
      cableSetup.specificElectricResistance,
      cableSetup.conductor.material.getElectricalResistivityTemperatureCoefficient,
      cableSetup,
      cigreLandCable33kVLineSegmentThermalModel.distanceCables,
    )
    val conductorLosses = calcLossesConductor(acResistance, current)
    val dielectricLosses =
      cableSetup.electricCapacitance.calculateSpecificDielectricLosses(
        phaseToGroundVoltage,
        cableSetup.frequency,
        cableSetup.tanDelta,
      )
    val acResistanceSheath = calcAcResistanceScreen(
      Some(screenLayer),
      stateWithBed.lineTemperatures.currentLineTemp3,
    )
    val sheathAverageDiameter =
      (screenLayer.innerDiameter + screenLayer.outerDiameter) / 2
    val sheathLosses = Seq("leading", "middle", "lagging").map { phase =>
      calcLossesScreen(
        cableSetup.layoutFormation,
        acResistance,
        acResistanceSheath,
        cigreLandCable33kVLineSegmentThermalModel.distanceCables,
        sheathAverageDiameter,
        phase,
        cableSetup.eddyCurrentsLossFactorScreen,
        conductorLosses,
      )
    }
    val lossesPerCable =
      conductorLosses + dielectricLosses + sheathLosses(1)
    val totalEnvironmentalResistance =
      bedResistance + soilResistance

    val independentT4 = t4Base + calcCableBedT4OuterCorrection(
      soilResistivity,
      bedResistivity,
      bedCenterDepth,
      bedRadius,
      3.0,
    )
    totalEnvironmentalResistance should approximate(independentT4)
    cells.map(_.resistance.toKelvinMetersPerWatt).sum should approximate(
      totalEnvironmentalResistance.toKelvinMetersPerWatt
    )

    val expectedCableSurfaceTemperature =
      groundTemperature + Celsius(
        lossesPerCable.toWattsPerMeter * totalEnvironmentalResistance.toKelvinMetersPerWatt
      )
    stationary.currentLineTemp5 should approximate(
      expectedCableSurfaceTemperature
    )
  }

  "return None from the non-uniform soil T4 when fewer than two layers are present" in {
    val singleLayer = LineSegmentThermalModel.SoilLayerInfo(
      defaultSoilType,
      Meters(0.0),
      Meters(-1.0),
    )
    val temperatureDifference = Quantities.getQuantity(20.0, CELSIUS)
    calcThermalResistanceToSoilNonUniform(
      LayoutFormation.FlatDistance,
      Meters(-0.5),
      Meters(0.044),
      Meters(0.098),
      WattsPerMeter(30.0),
      WattsPerMeter(33.59),
      WattsPerMeter(31.0),
      Seq(singleLayer),
      temperatureDifference,
    ) should be(None)

    calcThermalResistanceToSoilNonUniform(
      LayoutFormation.FlatDistance,
      Meters(-0.5),
      Meters(0.044),
      Meters(0.098),
      WattsPerMeter(30.0),
      WattsPerMeter(33.59),
      WattsPerMeter(31.0),
      Seq.empty,
      temperatureDifference,
    ) should be(None)
  }

  "calculate the non-uniform soil T4 for a cable within the topmost layer" in {
    val topSoilType = new SoilType(
      UUID.randomUUID(),
      "topSoil",
      Quantities.getQuantity(1.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(2.5, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val belowSoilType = new SoilType(
      UUID.randomUUID(),
      "belowSoil",
      Quantities.getQuantity(2.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.5, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val soilLayers = Seq(
      LineSegmentThermalModel.SoilLayerInfo(
        topSoilType,
        Meters(0.0),
        Meters(-0.7),
      ),
      LineSegmentThermalModel.SoilLayerInfo(
        belowSoilType,
        Meters(-0.7),
        Meters(-2.0),
      ),
    )
    val temperatureDifference = Quantities.getQuantity(20.0, CELSIUS)
    val topResistivity =
      topSoilType.currentThermalResistivity(temperatureDifference).toSquants
    val belowResistivity =
      belowSoilType.currentThermalResistivity(temperatureDifference).toSquants
    val depth = Meters(-0.5)
    val diameter = Meters(0.044)
    val distance = Meters(0.098)
    val lossLeading = WattsPerMeter(30.0)
    val lossMiddle = WattsPerMeter(33.59)
    val lossLagging = WattsPerMeter(31.0)

    val expected = calcThermalResistanceToSoilHorizontalLayerWithin(
      topResistivity,
      belowResistivity,
      Meters(0.2),
      Meters(0.5),
      diameter,
    ) + calcThermalResistanceMutualHorizontalLayerWithin(
      topResistivity,
      belowResistivity,
      Meters(0.2),
      Meters(0.5),
      distance,
    ) * ((lossLeading + lossLagging) / lossMiddle)

    val actual = calcThermalResistanceToSoilNonUniform(
      LayoutFormation.FlatDistance,
      depth,
      diameter,
      distance,
      lossLeading,
      lossMiddle,
      lossLagging,
      soilLayers,
      temperatureDifference,
    )

    actual match {
      case Some(value) => value should approximate(expected)
      case None        => fail("expected Some(non-uniform T4) but got None")
    }
  }

  "calculate the non-uniform soil T4 for a cable beneath the topmost layer" in {
    val topSoilType = new SoilType(
      UUID.randomUUID(),
      "topSoil",
      Quantities.getQuantity(1.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(2.5, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val belowSoilType = new SoilType(
      UUID.randomUUID(),
      "belowSoil",
      Quantities.getQuantity(2.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.5, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val soilLayers = Seq(
      LineSegmentThermalModel.SoilLayerInfo(
        topSoilType,
        Meters(0.0),
        Meters(-0.4),
      ),
      LineSegmentThermalModel.SoilLayerInfo(
        belowSoilType,
        Meters(-0.4),
        Meters(-2.0),
      ),
    )
    val temperatureDifference = Quantities.getQuantity(20.0, CELSIUS)
    val topResistivity =
      topSoilType.currentThermalResistivity(temperatureDifference).toSquants
    val belowResistivity =
      belowSoilType.currentThermalResistivity(temperatureDifference).toSquants
    val diameter = Meters(0.044)
    val distance = Meters(0.098)
    val lossLeading = WattsPerMeter(30.0)
    val lossMiddle = WattsPerMeter(33.59)
    val lossLagging = WattsPerMeter(31.0)

    val expected = calcThermalResistanceToSoilHorizontalLayerBeneath(
      belowResistivity,
      topResistivity,
      Meters(-0.6),
      diameter,
      Meters(0.4),
    ) + calcThermalResistanceMutualHorizontalLayerBeneath(
      belowResistivity,
      topResistivity,
      Meters(0.6),
      distance,
      Meters(0.2),
      Meters(0.4),
    ) * ((lossLeading + lossLagging) / lossMiddle)

    val actual = calcThermalResistanceToSoilNonUniform(
      LayoutFormation.FlatDistance,
      Meters(-0.6),
      diameter,
      distance,
      lossLeading,
      lossMiddle,
      lossLagging,
      soilLayers,
      temperatureDifference,
    )

    actual match {
      case Some(value) => value should approximate(expected)
      case None        => fail("expected Some(non-uniform T4) but got None")
    }
  }

  "return all correct thermal resistance for T4 / soil for three single core cables in flat formation" in {

    val cases = Table(
      (
        "specificThermalResistivitySoil",
        "depthCables",
        "diameterCableB",
        "distanceOfCables",
        "lossesCableA",
        "lossesCableB",
        "lossesCableC",
        "expectedRes",
      ),
      (1.0, -1.0, 0.098, 0.5, 47.0866497321, 47.5422569285, 46.8820830331,
        1.0358516741), // CIGRÉ Working Group B1.56, "Power cable rating examples for calculation tool verification", TB 880, p 161 T4
      (1.0, -1.0, 0.0358, 0.0358, 31.0, 33.59, 31.0,
        1.9324332635), // Anders 2005 p. 310-311
    )

    forAll(cases) {
      (
          specificThermalResistivity,
          depthCables,
          diameterCableB,
          distanceOfCables,
          lossesCableA,
          lossesCableB,
          lossesCableC,
          expectedRes,
      ) =>
        val specTherRes = KelvinMetersPerWatt(specificThermalResistivity)
        val depth = Meters(depthCables)
        val diameterB = Meters(diameterCableB)
        val distance = Meters(distanceOfCables)
        val lossA = WattsPerMeter(lossesCableA)
        val lossB = WattsPerMeter(lossesCableB)
        val lossC = WattsPerMeter(lossesCableC)
        val expectedThermalResistance = KelvinMetersPerWatt(expectedRes)

        val actual =
          calcThermalResistanceToSoilThreeSingleCoreFlatFormationDistance(
            specTherRes,
            depth,
            diameterB,
            distance,
            lossA,
            lossB,
            lossC,
          )

        actual should approximate(expectedThermalResistance)
    }
  }

  "return correct thermal resistance for three single-core cables in flat-touching formation" in {
    val actual = SoilThermalResistanceCalculations
      .calcThermalResistanceToSoilThreeSingleCoreFlatFormationTouching(
        KelvinMetersPerWatt(1.0),
        Meters(-1.0),
        Meters(0.044),
      )

    actual should approximate(
      KelvinMetersPerWatt(1.7961835029372892)
    ) // TODO DF add reference, Anders?
  }

  "return all correct thermal resistance for T4 / soil for three single core cables in trefoil touching formation" in {

    val cases = Table(
      (
        "specificThermalResistivitySoil",
        "depthCables",
        "diameterCable",
        "result",
      ),
      (
        1.0,
        -1.0,
        0.044,
        1.8524966955,
      ), // CIGRÉ Working Group B1.56, "Power cable rating examples for calculation tool verification, TB 880, p 161 T4
    )

    forAll(cases) {
      (
          specificThermalResistivity,
          depthCables,
          diameterCable,
          expectedRes,
      ) =>
        val specTherRes = KelvinMetersPerWatt(specificThermalResistivity)
        val depth = Meters(depthCables)
        val diameter = Meters(diameterCable)
        val expectedThermalResistance = KelvinMetersPerWatt(expectedRes)

        val actual = calcThermalResistanceToSoilThreeSingleCoreTrefoilTouching(
          specTherRes,
          depth,
          diameter,
        )

        actual should approximate(expectedThermalResistance)
    }
  }

  "test " in {

    val expected = Celsius(90.54602851242295) // S. 205 CIGRE
    val tick = 972000L

    val groundTemp = Celsius(20)

    val startingState =
      LineSegmentThermalModel.initState(
        cigreT880LandCable33kVCableSetup,
        cigreLandCable33kVLineSegmentThermalModel,
        groundTemp,
      )

    val current = Amperes(537.46)

    val actual =
      createAndCalcRCNetworkMvCableShortDuration(
        tick,
        startingState,
        current,
        groundTemp,
      )

    actual.currentLineTemp1 should approximate(expected)
  }

  "use the current cable voltage for dielectric losses in the RC network" in {
    val tick = 972000L
    val groundTemperature = Celsius(20)
    val initialState = LineSegmentThermalModel.initState(
      cigreT880LandCable33kVCableSetup,
      cigreLandCable33kVLineSegmentThermalModel,
      groundTemperature,
    )
    val expected = Celsius(20.94639208923625)

    val temperatureAtNominalVoltage =
      createAndCalcRCNetworkMvCableShortDuration(
        tick,
        initialState.copy(currentVoltage = Kilovolts(33)),
        Amperes(0),
        groundTemperature,
      )
    val temperatureAtDoubleVoltage =
      createAndCalcRCNetworkMvCableShortDuration(
        tick,
        initialState.copy(currentVoltage = Kilovolts(66)),
        Amperes(0),
        groundTemperature,
      )

    temperatureAtDoubleVoltage.currentLineTemp1 should be >
      temperatureAtNominalVoltage.currentLineTemp1

    temperatureAtDoubleVoltage.currentLineTemp1 should approximate(expected)
  }

  "allocate cable-bed environmental cells by material and volume" in { // TODO DF needs to be reviewed
    val cableRadius = Meters(0.05)
    val bedRadius = Meters(0.25)
    val soilOuterRadius = Meters(1.5)
    val bedResistance = KelvinMetersPerWatt(0.4)
    val soilResistance = KelvinMetersPerWatt(0.9)
    val bedHeatCapacity = JoulesPerCubicMeterKelvin(1.5e6)
    val soilHeatCapacity = JoulesPerCubicMeterKelvin(2.0e6)

    val cells = calcCableBedEnvironmentalCells(
      bedResistance,
      soilResistance,
      cableRadius,
      bedRadius,
      soilOuterRadius,
      bedHeatCapacity,
      soilHeatCapacity,
    )

    cells should have size 5
    cells
      .take(2)
      .map(_.resistance.toKelvinMetersPerWatt)
      .sum should approximate(
      bedResistance.toKelvinMetersPerWatt
    )
    cells
      .drop(2)
      .map(_.resistance.toKelvinMetersPerWatt)
      .sum should approximate(
      soilResistance.toKelvinMetersPerWatt
    )
    cells
      .take(2)
      .map(_.thermalCapacity.toJoulesPerMeterKelvin)
      .sum should approximate(
      math.Pi * (bedRadius.toMeters * bedRadius.toMeters - cableRadius.toMeters * cableRadius.toMeters) * bedHeatCapacity.toJoulesPerCubicMeterKelvin
    )
    cells
      .drop(2)
      .map(_.thermalCapacity.toJoulesPerMeterKelvin)
      .sum should approximate(
      math.Pi * (soilOuterRadius.toMeters * soilOuterRadius.toMeters - bedRadius.toMeters * bedRadius.toMeters) * soilHeatCapacity.toJoulesPerCubicMeterKelvin
    )
  }

  "preserve stationary T4 temperatures when bedding and outer soil match" in { // TODO DF needs to be reviewed
    val tick = 100000000L
    val laterTick = tick * 2
    val groundTemperature = Celsius(20)
    val bed = LineSegmentThermalModel.CableBed(
      Meters(0.6),
      Meters(0.4),
      defaultSoilType,
    )
    val modelWithoutBed = cigreLandCable33kVLineSegmentThermalModel.copy(
      cableBed = None
    )
    val modelWithBed = modelWithoutBed.copy(cableBed = Some(bed))
    val stateWithoutBed = LineSegmentThermalModel.initState(
      cigreT880LandCable33kVCableSetup,
      modelWithoutBed,
      groundTemperature,
    )
    val stateWithBed = LineSegmentThermalModel.initState(
      cigreT880LandCable33kVCableSetup,
      modelWithBed,
      groundTemperature,
    )

    val temperatureWithoutBed = createAndCalcRCNetworkMvCableShortDuration(
      tick,
      stateWithoutBed,
      Amperes(537.46),
      groundTemperature,
    )
    val temperatureWithBed = createAndCalcRCNetworkMvCableShortDuration(
      tick,
      stateWithBed,
      Amperes(537.46),
      groundTemperature,
    )
    val laterTemperatureWithBed = createAndCalcRCNetworkMvCableShortDuration(
      laterTick,
      stateWithBed,
      Amperes(537.46),
      groundTemperature,
    )

    temperatureWithBed.currentLineTemp5 should approximate(
      temperatureWithoutBed.currentLineTemp5
    )
    val temperaturesAtTick = Seq(
      temperatureWithBed.currentLineTemp1,
      temperatureWithBed.currentLineTemp2,
      temperatureWithBed.currentLineTemp3,
      temperatureWithBed.currentLineTemp4,
      temperatureWithBed.currentLineTemp5,
      temperatureWithBed.currentLineTemp6,
      temperatureWithBed.currentLineTemp7,
      temperatureWithBed.currentLineTemp8,
      temperatureWithBed.currentLineTemp9,
      temperatureWithBed.currentLineTemp10,
    )
    val temperaturesAtLaterTick = Seq(
      laterTemperatureWithBed.currentLineTemp1,
      laterTemperatureWithBed.currentLineTemp2,
      laterTemperatureWithBed.currentLineTemp3,
      laterTemperatureWithBed.currentLineTemp4,
      laterTemperatureWithBed.currentLineTemp5,
      laterTemperatureWithBed.currentLineTemp6,
      laterTemperatureWithBed.currentLineTemp7,
      laterTemperatureWithBed.currentLineTemp8,
      laterTemperatureWithBed.currentLineTemp9,
      laterTemperatureWithBed.currentLineTemp10,
    )
    temperaturesAtTick.zip(temperaturesAtLaterTick).foreach {
      case (temperature, laterTemperature) =>
        laterTemperature should approximate(temperature)
    }
    Seq(
      temperatureWithBed.currentLineTemp6,
      temperatureWithBed.currentLineTemp7,
      temperatureWithBed.currentLineTemp8,
      temperatureWithBed.currentLineTemp9,
      temperatureWithBed.currentLineTemp10,
    ).foreach(_ should not be Celsius(0))
  }

  "match the independent T4 resistance in the stationary cable-bed network" in { // TODO DF needs to be reviewed
    val tick = 100000000L
    val groundTemperature = Celsius(20)
    val current = Amperes(537.46)
    val bed = LineSegmentThermalModel.CableBed(
      Meters(0.6),
      Meters(0.4),
      defaultSoilType,
    )
    val modelWithBed =
      cigreLandCable33kVLineSegmentThermalModel.copy(cableBed = Some(bed))
    val stateWithBed = LineSegmentThermalModel.initState(
      cigreT880LandCable33kVCableSetup,
      modelWithBed,
      groundTemperature,
    )
    val cableSetup = cigreT880LandCable33kVCableSetup
    val cableOuterDiameter =
      cableSetup.layersJackElements.map(_.outerDiameter).maxOption match {
        case Some(diameter) => diameter
        case None =>
          fail("Jack layer expected for environmental resistance calculation")
      }
    val screenLayer = cableSetup.screenLayer match {
      case Some(layer) => layer
      case None => fail("Screen layer expected for sheath loss calculation")
    }

    val stationary = createAndCalcRCNetworkMvCableShortDuration(
      tick,
      stateWithBed,
      current,
      groundTemperature,
    )

    val temperatureDifference = Quantities.getQuantity(
      (stateWithBed.lineTemperatures.currentLineTemp5 - groundTemperature).toCelsiusDegrees,
      CELSIUS,
    )
    val soilResistivity =
      defaultSoilType.currentThermalResistivity(temperatureDifference).toSquants
    val bedResistivity =
      bed.soilType.currentThermalResistivity(temperatureDifference).toSquants
    val bedRadius = calcCableBedEquivalentRadius(bed.width, bed.height)
    val bedCenterDepth =
      Meters(-cigreLandCable33kVLineSegmentThermalModel.depthCables.toMeters)
    val t4Base = calcThermalResistanceToSoilThreeSingleCoreTrefoilTouching(
      bedResistivity,
      cigreLandCable33kVLineSegmentThermalModel.depthCables,
      cableOuterDiameter,
    )
    val (bedResistance, soilResistance) = calcCableBedT4Split(
      t4Base,
      bedResistivity,
      soilResistivity,
      bedCenterDepth,
      bedRadius,
      3.0,
    )
    val cableOuterRadius = cableOuterDiameter / 2d
    val soilOuterRadius = calcSoilModelOuterRadius(bedCenterDepth, bedRadius)
    val cells = calcCableBedEnvironmentalCells(
      bedResistance,
      soilResistance,
      cableOuterRadius,
      bedRadius,
      soilOuterRadius,
      bed.soilType.getVolumetricHeatCapacity.toSquantsJoulePerCubicMeterKelvin,
      defaultSoilType.getVolumetricHeatCapacity.toSquantsJoulePerCubicMeterKelvin,
    )

    val phaseToGroundVoltage =
      Volts(stateWithBed.currentVoltage.toVolts / sqrt(3))
    val acResistance = calcAcResistance(
      cableSetup.specificElectricResistance,
      cableSetup.conductor.material.getElectricalResistivityTemperatureCoefficient,
      cableSetup,
      cigreLandCable33kVLineSegmentThermalModel.distanceCables,
    )
    val conductorLosses = calcLossesConductor(acResistance, current)
    val dielectricLosses =
      cableSetup.electricCapacitance.calculateSpecificDielectricLosses(
        phaseToGroundVoltage,
        cableSetup.frequency,
        cableSetup.tanDelta,
      )
    val acResistanceSheath = calcAcResistanceScreen(
      Some(screenLayer),
      stateWithBed.lineTemperatures.currentLineTemp3,
    )
    val sheathAverageDiameter =
      (screenLayer.innerDiameter + screenLayer.outerDiameter) / 2
    val sheathLosses = Seq("leading", "middle", "lagging").map { phase =>
      calcLossesScreen(
        cableSetup.layoutFormation,
        acResistance,
        acResistanceSheath,
        cigreLandCable33kVLineSegmentThermalModel.distanceCables,
        sheathAverageDiameter,
        phase,
        cableSetup.eddyCurrentsLossFactorScreen,
        conductorLosses,
      )
    }
    val lossesPerCable =
      conductorLosses + dielectricLosses + sheathLosses(1)
    val totalEnvironmentalResistance =
      bedResistance + soilResistance

    val independentT4 = t4Base + calcCableBedT4OuterCorrection(
      soilResistivity,
      bedResistivity,
      bedCenterDepth,
      bedRadius,
      3.0,
    )
    totalEnvironmentalResistance should approximate(independentT4)
    cells.map(_.resistance.toKelvinMetersPerWatt).sum should approximate(
      totalEnvironmentalResistance.toKelvinMetersPerWatt
    )

    val expectedCableSurfaceTemperature =
      groundTemperature + Celsius(
        lossesPerCable.toWattsPerMeter * totalEnvironmentalResistance.toKelvinMetersPerWatt
      )
    stationary.currentLineTemp5 should approximate(
      expectedCableSurfaceTemperature
    )
  }

  "return None from the non-uniform soil T4 when fewer than two layers are present" in {
    val singleLayer = LineSegmentThermalModel.SoilLayerInfo(
      defaultSoilType,
      Meters(0.0),
      Meters(-1.0),
    )
    val temperatureDifference = Quantities.getQuantity(20.0, CELSIUS)
    calcThermalResistanceToSoilNonUniform(
      LayoutFormation.FlatDistance,
      Meters(-0.5),
      Meters(0.044),
      Meters(0.098),
      WattsPerMeter(30.0),
      WattsPerMeter(33.59),
      WattsPerMeter(31.0),
      Seq(singleLayer),
      temperatureDifference,
    ) should be(None)

    calcThermalResistanceToSoilNonUniform(
      LayoutFormation.FlatDistance,
      Meters(-0.5),
      Meters(0.044),
      Meters(0.098),
      WattsPerMeter(30.0),
      WattsPerMeter(33.59),
      WattsPerMeter(31.0),
      Seq.empty,
      temperatureDifference,
    ) should be(None)
  }

  "calculate the non-uniform soil T4 for a cable within the topmost layer" in {
    val topSoilType = new SoilType(
      UUID.randomUUID(),
      "topSoil",
      Quantities.getQuantity(1.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(2.5, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val belowSoilType = new SoilType(
      UUID.randomUUID(),
      "belowSoil",
      Quantities.getQuantity(2.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.5, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val soilLayers = Seq(
      LineSegmentThermalModel.SoilLayerInfo(
        topSoilType,
        Meters(0.0),
        Meters(-0.7),
      ),
      LineSegmentThermalModel.SoilLayerInfo(
        belowSoilType,
        Meters(-0.7),
        Meters(-2.0),
      ),
    )
    val temperatureDifference = Quantities.getQuantity(20.0, CELSIUS)
    val topResistivity =
      topSoilType.currentThermalResistivity(temperatureDifference).toSquants
    val belowResistivity =
      belowSoilType.currentThermalResistivity(temperatureDifference).toSquants
    val depth = Meters(-0.5)
    val diameter = Meters(0.044)
    val distance = Meters(0.098)
    val lossLeading = WattsPerMeter(30.0)
    val lossMiddle = WattsPerMeter(33.59)
    val lossLagging = WattsPerMeter(31.0)

    val expected = calcThermalResistanceToSoilHorizontalLayerWithin(
      topResistivity,
      belowResistivity,
      Meters(0.2),
      Meters(0.5),
      diameter,
    ) + calcThermalResistanceMutualHorizontalLayerWithin(
      topResistivity,
      belowResistivity,
      Meters(0.2),
      Meters(0.5),
      distance,
    ) * ((lossLeading + lossLagging) / lossMiddle)

    val actual = calcThermalResistanceToSoilNonUniform(
      LayoutFormation.FlatDistance,
      depth,
      diameter,
      distance,
      lossLeading,
      lossMiddle,
      lossLagging,
      soilLayers,
      temperatureDifference,
    )

    actual match {
      case Some(value) => value should approximate(expected)
      case None        => fail("expected Some(non-uniform T4) but got None")
    }
  }

  "calculate the non-uniform soil T4 for a cable beneath the topmost layer" in {
    val topSoilType = new SoilType(
      UUID.randomUUID(),
      "topSoil",
      Quantities.getQuantity(1.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(2.5, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val belowSoilType = new SoilType(
      UUID.randomUUID(),
      "belowSoil",
      Quantities.getQuantity(2.0, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.5, KELVIN_METRE_PER_WATT),
      Quantities.getQuantity(1.0, JOULE_PER_CUBIC_METRE_KELVIN),
      Quantities.getQuantity(15.0, CELSIUS),
    )
    val soilLayers = Seq(
      LineSegmentThermalModel.SoilLayerInfo(
        topSoilType,
        Meters(0.0),
        Meters(-0.4),
      ),
      LineSegmentThermalModel.SoilLayerInfo(
        belowSoilType,
        Meters(-0.4),
        Meters(-2.0),
      ),
    )
    val temperatureDifference = Quantities.getQuantity(20.0, CELSIUS)
    val topResistivity =
      topSoilType.currentThermalResistivity(temperatureDifference).toSquants
    val belowResistivity =
      belowSoilType.currentThermalResistivity(temperatureDifference).toSquants
    val diameter = Meters(0.044)
    val distance = Meters(0.098)
    val lossLeading = WattsPerMeter(30.0)
    val lossMiddle = WattsPerMeter(33.59)
    val lossLagging = WattsPerMeter(31.0)

    val expected = calcThermalResistanceToSoilHorizontalLayerBeneath(
      belowResistivity,
      topResistivity,
      Meters(-0.6),
      diameter,
      Meters(0.4),
    ) + calcThermalResistanceMutualHorizontalLayerBeneath(
      belowResistivity,
      topResistivity,
      Meters(0.6),
      distance,
      Meters(0.2),
      Meters(0.4),
    ) * ((lossLeading + lossLagging) / lossMiddle)

    val actual = calcThermalResistanceToSoilNonUniform(
      LayoutFormation.FlatDistance,
      Meters(-0.6),
      diameter,
      distance,
      lossLeading,
      lossMiddle,
      lossLagging,
      soilLayers,
      temperatureDifference,
    )

    actual match {
      case Some(value) => value should approximate(expected)
      case None        => fail("expected Some(non-uniform T4) but got None")
    }
  }

  "calculate the soil thermal capacity for the two-layer dry zone model" in {
    val depthCable = Meters(-0.6)
    val cableDiameter = Meters(0.0526)
    val volumetricHeatCapacity = JoulesPerCubicMeterKelvin(2000000.0)

    val rCable = cableDiameter.toMeters / 2d
    val lnK = calcGeometricFactor(depthCable, cableDiameter)
    val k = math.exp(lnK)
    val rOuter = rCable * k
    val expectedJoulePerMeterKelvin = JoulesPerMeterKelvin(
      math.Pi * (rOuter * rOuter - rCable * rCable) * 2000000.0
    )

    val actual = calcSoilThermalCapacityDryZone(
      volumetricHeatCapacity,
      depthCable,
      cableDiameter,
    )

    actual should approximate(expectedJoulePerMeterKelvin)
  }

  "return zero soil thermal capacity for the two-layer model if volumetric heat capacity is zero" in {
    val result = calcSoilThermalCapacityDryZone(
      JoulesPerCubicMeterKelvin(0.0),
      Meters(-0.6),
      Meters(0.0526),
    )
    result should approximate(JoulesPerMeterKelvin(0.0))
  }
}
