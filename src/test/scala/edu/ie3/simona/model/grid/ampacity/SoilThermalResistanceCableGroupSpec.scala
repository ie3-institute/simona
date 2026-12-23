/*
 * © 2026. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.model.grid.ampacity

import edu.ie3.simona.model.grid.ampacity.SoilThermalResistanceCableGroup.*

import edu.ie3.simona.test.common.UnitSpec
import edu.ie3.util.quantities.thermal.{KelvinMetersPerWatt, ThermalResistivity}

import squants.thermal.{Celsius, Temperature}
import squants.Meters

class SoilThermalResistanceCableGroupSpec extends UnitSpec {

  implicit val resistanceTolerance: ThermalResistivity = KelvinMetersPerWatt(
    1e-10
  )
  implicit val tolerance: Double = 1e-10
  implicit val temperatureTolerance: Temperature = Celsius(1e-3)

  "return the correct mutual thermal resistance for two cables beneath a horizontal layer" in {
    val soilRes = KelvinMetersPerWatt(0.7)
    val h = Meters(0.7)
    val s = Meters(0.04)
    val a = Meters(0.6)
    val t = Meters(0.1)
    val actual = calcThermalResistanceMutualHorizontalLayerBeneath(
      soilRes,
      soilRes,
      h,
      s,
      a,
      t,
    )
    val expectedUniform = KelvinMetersPerWatt(
      0.7 / (4 * scala.math.Pi) * scala.math.log(
        (4 * 0.7 * 0.7 + 0.04 * 0.04) / (0.04 * 0.04)
      )
    )
    {
      implicit val looseTol: ThermalResistivity = KelvinMetersPerWatt(1e-3)
      actual should approximate(expectedUniform)
    }
    val rLow = calcThermalResistanceMutualHorizontalLayerBeneath(
      soilRes,
      KelvinMetersPerWatt(0.5),
      h,
      s,
      a,
      t,
    )
    val rHigh = calcThermalResistanceMutualHorizontalLayerBeneath(
      soilRes,
      KelvinMetersPerWatt(2.5),
      h,
      s,
      a,
      t,
    )
    rHigh should approximate(KelvinMetersPerWatt(0.43204384824))
    rLow should approximate(KelvinMetersPerWatt(0.391481295176))
  }

  "return the correct mutual thermal resistance for two cables within a horizontal layer" in {
    val soilRes = KelvinMetersPerWatt(0.7)
    val a = Meters(0.3)
    val h = Meters(0.7)
    val s = Meters(0.04)
    val actual = calcThermalResistanceMutualHorizontalLayerWithin(
      soilRes,
      soilRes,
      a,
      h,
      s,
    )
    val expectedUniform = KelvinMetersPerWatt(
      0.7 / (4 * scala.math.Pi) * scala.math.log(
        (4 * 0.7 * 0.7 + 0.04 * 0.04) / (0.04 * 0.04)
      )
    )
    {
      implicit val looseTol: ThermalResistivity = KelvinMetersPerWatt(1e-3)
      actual should approximate(expectedUniform)
    }
    val rLow = calcThermalResistanceMutualHorizontalLayerWithin(
      soilRes,
      KelvinMetersPerWatt(1.0),
      a,
      h,
      s,
    )
    val rHigh = calcThermalResistanceMutualHorizontalLayerWithin(
      soilRes,
      KelvinMetersPerWatt(2.5),
      a,
      h,
      s,
    )
    rHigh should approximate(KelvinMetersPerWatt(0.434467705539))
    rLow should approximate(KelvinMetersPerWatt(0.4089204052403))
  }

}
