/*
 * © 2026. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.api

import edu.ie3.datamodel.models.value.PValue
import edu.ie3.simona.api.data.model.em.{
  PowerLimitFlexOptions as ExtPowerLimitFlexOptions,
  SetPoint,
}
import edu.ie3.simona.exceptions.FlexException
import edu.ie3.simona.ontology.messages.flex.{
  EnergyBoundariesFlexOptions,
  PowerLimitFlexOptions,
}
import edu.ie3.simona.ontology.messages.flex.FlexibilityMessage.{
  IssueDisaggregatedControl,
  IssueFlexControl,
  IssueNoControl,
  IssuePowerControl,
}
import edu.ie3.simona.test.common.UnitSpec
import squants.energy.Kilowatts
import edu.ie3.util.scala.quantities.QuantityConversionUtils.toQuantity

import java.util.UUID
import scala.jdk.CollectionConverters.MapHasAsJava

class FlexConversionSpec extends UnitSpec {

  "FlexConversion" should {

    "convert external set points to internal control messages" in {
      val receiver = UUID.randomUUID()
      val child = UUID.randomUUID()

      val powerSetPoint =
        new SetPoint.AggregatedSetPoint(receiver, Kilowatts(5).toQuantity)

      FlexConversion.convert(1L, powerSetPoint) shouldBe
        IssuePowerControl(1L, Kilowatts(5))

      val noControlSetPoint =
        new SetPoint.AggregatedSetPoint(receiver)

      FlexConversion.convert(1L, noControlSetPoint) shouldBe
        IssueNoControl(1L)

      val disaggregatedSetPoint = new SetPoint.DisaggregatedSetPoints(
        receiver,
        Map(
          child -> new PValue(Kilowatts(3).toQuantity)
        ).asJava,
      )

      FlexConversion.convert(1L, disaggregatedSetPoint) shouldBe
        IssueDisaggregatedControl(1L, Map(child -> Kilowatts(3)))
    }

    "convert internal control messages to external set points" in {
      val receiver = UUID.randomUUID()
      val child = UUID.randomUUID()

      val controls: Seq[IssueFlexControl] = Seq(
        IssueNoControl(1L),
        IssuePowerControl(1L, Kilowatts(5)),
        IssueDisaggregatedControl(1L, Map(child -> Kilowatts(3))),
      )

      controls.foreach { control =>
        val setPoint = FlexConversion.convert(receiver, control)
        FlexConversion.convert(1L, setPoint) shouldBe control
      }
    }

    "convert power-limit options in both directions" in {
      val receiver = UUID.randomUUID()
      val model = UUID.randomUUID()

      val internalOptions =
        PowerLimitFlexOptions(
          Kilowatts(1),
          Kilowatts(0),
          Kilowatts(2),
        )

      val externalOptions = FlexConversion.convertOptions(
        internalOptions,
        receiver,
        model,
      )

      externalOptions.isInstanceOf[ExtPowerLimitFlexOptions] shouldBe true
      FlexConversion.convertOptions(externalOptions) shouldBe internalOptions
    }

    "throw for unsupported internal flex options" in {
      val receiver = UUID.randomUUID()
      val model = UUID.randomUUID()

      intercept[FlexException] {
        FlexConversion.convertOptions(
          EnergyBoundariesFlexOptions(Seq.empty),
          receiver,
          model,
        )
      }
    }

    "throw for a null set point" in {
      intercept[FlexException] {
        FlexConversion.convert(1L, null: SetPoint)
      }
    }
  }
}
