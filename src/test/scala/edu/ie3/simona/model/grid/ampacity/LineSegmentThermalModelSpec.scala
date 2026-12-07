/*
 * © 2022. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.model.grid.ampacity

import edu.ie3.simona.model.grid.ampacity.CableLossCalculations.*
import edu.ie3.simona.model.grid.ampacity.LineSegmentThermalModel.LineState
import edu.ie3.simona.model.grid.ampacity.RCNetworkCalculations.createAndCalcRCNetworkMvCableShortDuration
import edu.ie3.simona.model.grid.ampacity.SoilThermalResistanceCalculations.*
import edu.ie3.simona.service.Data.SecondaryData.CurrentVoltage
import edu.ie3.simona.test.common.input.LineSegmentThermalModelInputData
import edu.ie3.simona.test.common.{UnitSpec, WeatherTestData}
import edu.ie3.util.scala.quantities.QuantityConversionUtils.*
import edu.ie3.util.scala.quantities.SquantsUtils.RichSpecificCapacitance
import org.scalatest.matchers.should.Matchers
import squants.electro.{Kilovolts, Volts}
import squants.energy.{KilowattHours, Kilowatts}
import squants.thermal.Celsius
import squants.{Amperes, Energy, Kelvin, Meters, Power, Temperature}

import scala.math.sqrt

class LineSegmentThermalModelSpec
    extends UnitSpec
    with LineSegmentThermalModelInputData
    with WeatherTestData
    with Matchers {

  // Testing tolerances
  given Power = Kilowatts(1e-10)
  given Energy = KilowattHours(1e-5)
  given Temperature = Kelvin(1e-3)
  given Double = 1e-10

  "LineSegmentThermalModel" should {

    "Determine the current state" in {
      val cases = Table(
        (
          "tick",
          "cableSetup",
          "lineSegmentModel",
          "groundTemp",
          "lineCurrent",
          "expectedLineTemperature",
        ),
        (
          72000L,
          cigreT880LandCable33kVCableSetup,
          cigreLandCable33kVLineSegmentThermalModel,
          20d,
          537d,
          90.06323851210671, // approx 90°C
        ), // CIGRE TB880 S. 205
        (
          3600L,
          cigreT880LandCable33kVCableSetup,
          cigreLandCable33kVLineSegmentThermalModel,
          20d,
          537d,
          39.121387201467826,
        ),
        (
          72000L,
          cigreT880LandCable33kVCableSetup,
          cigreLandCable33kVLineSegmentThermalModel,
          5d,
          537d,
          75.24416294402734,
        ),
        (
          72000L,
          andersSingleCore10kVCableSetup,
          andersLineSegmentThermalModel,
          15d,
          629d,
          93.96992780151233,
        ), // a bit too much because of overestimated screen ac resistance, but on the safe side.
      )

      forAll(cases) {
        (
            tick,
            cableSetup,
            lineSegmentModel,
            initGroundTemp,
            lineCurrent,
            exptLineTemperature,
        ) =>

          val initialGroundTemperature = Celsius(initGroundTemp)

          val startingState: LineState = LineSegmentThermalModel.initState(
            cableSetup,
            lineSegmentModel,
            initialGroundTemperature,
          )

          val currentModel: LineSegmentThermalModel =
            startingState.currentLineSegmentThermalModel

          val current = Amperes(lineCurrent)

          val expectedLineTemp = Celsius(exptLineTemperature)

          val updatedState: LineState = currentModel.determineState(
            tick,
            startingState,
            current,
            defaultSimulationStart,
          )

          updatedState.lineTemperatures.currentLineTemp1 should approximate(
            expectedLineTemp
          )
      }
    }

    "throw an exception for positive cable depth" in {
      an[IllegalArgumentException] should be thrownBy {
        LineSegmentThermalModel.determineWeightsGroundTemperatures(
          Meters(0.5)
        )
      }
    }

    "determine temperature level weights based on cable depth" in {
      val cases = Table(
        ("depth", "expectedW3", "expectedW4"),
        (-0.3, 1.0, 0.0), // below lower bound
        (-0.64, 1.0, 0.0), // exactly lower bound
        (-1.0, 0.7251908397, 0.274809160305), // typical cable depth
        (-1.95, 0.0, 1.0), // exactly upper bound
        (-2.5, 0.0, 1.0), // above upper bound
        ((-0.64 - 1.95) / 2.0, 0.5, 0.5), // midpoint interpolation
      )

      forAll(cases) { (depth, expectedW3, expectedW4) =>
        val d = Meters(depth)
        val (w3, w4) =
          LineSegmentThermalModel.determineWeightsGroundTemperatures(d)

        w3 should approximate(expectedW3)
        w4 should approximate(expectedW4)
        (w3 + w4) should approximate(1.0)
      }
    }

    "create results with the line and ground temperature for the given state" in {
      val initialGroundTemperature = Celsius(20d)

      val state: LineState = LineSegmentThermalModel.initState(
        cigreT880LandCable33kVCableSetup,
        cigreLandCable33kVLineSegmentThermalModel,
        initialGroundTemperature,
      )

      val updatedState =
        cigreLandCable33kVLineSegmentThermalModel.determineState(
          3600L,
          state,
          Amperes(537d),
          defaultSimulationStart,
        )

      val results = cigreLandCable33kVLineSegmentThermalModel
        .createResults(updatedState, defaultSimulationStart)
        .toList

      results should have size 1
      val result = results.head
      result.getTime shouldBe defaultSimulationStart
      result.getInputModel shouldBe cigreLandCable33kVLineSegmentThermalModel.uuid
      result.getLineSegmentTemperature.getValue.doubleValue should approximate(
        updatedState.lineTemperatures.currentLineTemp1.inCelsius.value
      )
      result.getGroundTemperature.getValue.doubleValue should approximate(
        initialGroundTemperature.inCelsius.value
      )
    }

    "handle mixed weather and voltage data" in {
      val initialState = LineSegmentThermalModel.initState(
        cigreT880LandCable33kVCableSetup,
        cigreLandCable33kVLineSegmentThermalModel,
        Celsius(20),
      )
      val receivedVoltage = Kilovolts(20)
      val updatedState = cigreLandCable33kVLineSegmentThermalModel.handleInput(
        initialState,
        Seq(
          weatherData,
          CurrentVoltage(
            cigreLandCable33kVLineSegmentThermalModel.uuid,
            receivedVoltage,
          ),
        ),
      )
      val (weightTempLvl3, weightTempLvl4) =
        LineSegmentThermalModel.determineWeightsGroundTemperatures(
          cigreLandCable33kVLineSegmentThermalModel.depthCables
        )
      val groundTempLvl3 = weatherData.groundTempLvl3.getOrElse(
        fail("Test weather data must provide ground temperature level 3.")
      )
      val groundTempLvl4 = weatherData.groundTempLvl4.getOrElse(
        fail("Test weather data must provide ground temperature level 4.")
      )
      val expectedGroundTemperature =
        groundTempLvl3 * weightTempLvl3 + groundTempLvl4 * weightTempLvl4

      updatedState.currentVoltage.shouldBe(receivedVoltage)
      updatedState.groundTemperature.should(
        approximate(expectedGroundTemperature)
      )
    }

    "derive the ground temperature at cable depth from weather data" in {
      val (weightTempLvl3, weightTempLvl4) =
        LineSegmentThermalModel.determineWeightsGroundTemperatures(
          cigreLandCable33kVLineSegmentThermalModel.depthCables
        )
      val groundTempLvl3 = weatherData.groundTempLvl3.getOrElse(
        fail("Test weather data must provide ground temperature level 3.")
      )
      val groundTempLvl4 = weatherData.groundTempLvl4.getOrElse(
        fail("Test weather data must provide ground temperature level 4.")
      )
      val expectedGroundTemperature =
        groundTempLvl3 * weightTempLvl3 + groundTempLvl4 * weightTempLvl4

      LineSegmentThermalModel
        .groundTemperatureFromWeather(
          cigreLandCable33kVLineSegmentThermalModel.depthCables,
          weatherData,
        )
        .should(approximate(expectedGroundTemperature))
    }

    "throw an exception if a ground temperature level is missing" in {
      an[IllegalArgumentException] should be thrownBy {
        LineSegmentThermalModel.groundTemperatureFromWeather(
          cigreLandCable33kVLineSegmentThermalModel.depthCables,
          weatherData.copy(groundTempLvl3 = None),
        )
      }

      an[IllegalArgumentException] should be thrownBy {
        LineSegmentThermalModel.groundTemperatureFromWeather(
          cigreLandCable33kVLineSegmentThermalModel.depthCables,
          weatherData.copy(groundTempLvl4 = None),
        )
      }
    }

    "initialize outer-soil and cable-bed thermal capacities" in {
      val model = cigreLandCable33kVLineSegmentThermalModel.copy(
        cableBed = Some(
          LineSegmentThermalModel.CableBed(
            Meters(0.6),
            Meters(0.4),
            cigreLandCable33kVLineSegmentThermalModel.soilType,
          )
        )
      )

      val initialized = LineSegmentThermalModel
        .initState(
          cigreT880LandCable33kVCableSetup,
          model,
          Celsius(20),
        )
        .currentLineSegmentThermalModel

      val volumetricHeatCapacity =
        model.soilType.getVolumetricHeatCapacity.toSquantsJoulePerCubicMeterKelvin
      val bed = model.cableBed match {
        case Some(bedValue) => bedValue
        case None           => fail("Test model must provide a cable bed.")
      }
      val bedArea = bed.width * bed.height
      val maxJackDiameter =
        cigreT880LandCable33kVCableSetup.layersJackElements
          .map(_.outerDiameter)
          .maxOption
          .getOrElse(
            fail("Jack layer expected for soil thermal capacity calculation.")
          )

      initialized.thermalCapacityCe shouldBe calcSoilThermalCapacityDryZone(
        volumetricHeatCapacity,
        model.depthCables,
        maxJackDiameter,
      )
      initialized.thermalCapacityCb shouldBe volumetricHeatCapacity * bedArea
    }

    "activate the dry zone when the cable outer surface exceeds the limit over-temperature" in {
      val groundTemperature = Celsius(20d)
      val state = LineSegmentThermalModel.initState(
        cigreT880LandCable33kVCableSetup,
        cigreLandCable33kVLineSegmentThermalModel,
        groundTemperature,
      )

      val updatedState =
        cigreLandCable33kVLineSegmentThermalModel.determineState(
          72000L,
          state,
          Amperes(537d),
          defaultSimulationStart,
        )

      updatedState.dryZoneActive shouldBe true
    }

    "keep the dry zone inactive when the cable outer surface stays below the limit over-temperature" in {
      val groundTemperature = Celsius(20d)
      val state = LineSegmentThermalModel.initState(
        cigreT880LandCable33kVCableSetup,
        cigreLandCable33kVLineSegmentThermalModel,
        groundTemperature,
      )

      val updatedState =
        cigreLandCable33kVLineSegmentThermalModel.determineState(
          3600L,
          state,
          Amperes(0d),
          defaultSimulationStart,
        )

      updatedState.dryZoneActive shouldBe false
    }

    "use the two-layer dry zone resistance in the stationary cable outer surface temperature" in {
      val tick = 100000000L
      val groundTemperature = Celsius(20d)
      val current = Amperes(537.46)
      val model = cigreLandCable33kVLineSegmentThermalModel
      val stateWithDryZone = LineSegmentThermalModel
        .initState(
          cigreT880LandCable33kVCableSetup,
          model,
          groundTemperature,
        )
        .copy(dryZoneActive = true)
      val cableSetup = cigreT880LandCable33kVCableSetup
      val cableOuterDiameter =
        cableSetup.layersJackElements.map(_.outerDiameter).maxOption match {
          case Some(diameter) => diameter
          case None => fail("Jack layer expected for the thermal model")
        }
      val screenLayer = cableSetup.screenLayer match {
        case Some(layer) => layer
        case None => fail("Screen layer expected for sheath loss calculation")
      }

      val stationary = createAndCalcRCNetworkMvCableShortDuration(
        tick,
        stateWithDryZone,
        current,
        groundTemperature,
      )

      val phaseToGroundVoltage =
        Volts(stateWithDryZone.currentVoltage.toVolts / sqrt(3))
      val acResistance = calcAcResistance(
        cableSetup.specificElectricResistance,
        cableSetup.conductor.material.getElectricalResistivityTemperatureCoefficient,
        cableSetup,
        model.distanceCables,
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
        stateWithDryZone.lineTemperatures.currentLineTemp3,
      )
      val sheathAverageDiameter =
        (screenLayer.innerDiameter + screenLayer.outerDiameter) / 2
      val sheathLosses = calcLossesScreen(
        cableSetup.layoutFormation,
        acResistance,
        acResistanceSheath,
        model.distanceCables,
        sheathAverageDiameter,
        "middle",
        cableSetup.eddyCurrentsLossFactorScreen,
        conductorLosses,
      )
      val lossesPerCable =
        conductorLosses + dielectricLosses + sheathLosses
      val dryZoneResistance = calcThermalResistanceToSoilDryZone(
        model.soilType,
        model.depthCables,
        cableOuterDiameter,
        lossesPerCable,
      )

      val expectedCableSurfaceTemperature =
        groundTemperature + Celsius(
          lossesPerCable.toWattsPerMeter * dryZoneResistance.toKelvinMetersPerWatt
        )
      stationary.currentLineTemp5 should approximate(
        expectedCableSurfaceTemperature
      )
    }
  }
}
