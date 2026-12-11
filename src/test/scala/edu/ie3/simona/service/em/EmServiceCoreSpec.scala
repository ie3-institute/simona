/*
 * © 2025. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.service.em

import edu.ie3.simona.agent.em.EmAgent
import edu.ie3.simona.api.data.connection.ExtEmDataConnection.EmMode
import edu.ie3.simona.api.data.model.em.{
  EmCommunicationMessage,
  FlexOptionRequest,
  SetPoint,
  PowerLimitFlexOptions as ExtPowerLimitFlexOptions,
}
import edu.ie3.simona.api.ontology.em.ProvideEmData
import edu.ie3.simona.ontology.messages.SchedulerMessage
import edu.ie3.simona.ontology.messages.ServiceMessage.EmServiceRegistration
import edu.ie3.simona.ontology.messages.flex.FlexibilityMessage.{
  FlexActivation,
  IssueFlexControl,
  IssueNoControl,
  IssuePowerControl,
  ProvideFlexOptions,
}
import edu.ie3.simona.ontology.messages.flex.{
  FlexibilityMessage,
  PowerLimitFlexOptions,
}
import edu.ie3.simona.test.common.UnitSpec
import edu.ie3.simona.config.InputConfig.{Grid, GridDatasource}
import edu.ie3.simona.config.OutputConfig.Base
import edu.ie3.simona.config.{InputConfig, OutputConfig, SimonaConfig}
import edu.ie3.simona.util.{ReceiveDataMap, ReceiveMultiDataMap}
import edu.ie3.util.quantities.QuantityUtils.asKiloWatt
import edu.ie3.util.scala.quantities.DefaultQuantities.zeroKW
import org.apache.pekko.actor.testkit.typed.scaladsl.{
  ScalaTestWithActorTestKit,
  TestProbe,
}
import org.slf4j.{Logger, LoggerFactory}
import squants.energy.{Kilowatts, Power, Watts}

import java.time.ZonedDateTime
import java.util.UUID
import scala.jdk.CollectionConverters.MapHasAsJava

class EmServiceCoreSpec extends ScalaTestWithActorTestKit with UnitSpec {

  private val simonaConfig: SimonaConfig = SimonaConfig(
    input = InputConfig(
      grid = Grid(
        datasource = GridDatasource(
          id = "csv"
        )
      )
    ),
    output = OutputConfig(
      base = Base(
        addTimestampToOutputDir = false,
        dir = "testOutput/",
      )
    ),
    powerflow = Some(
      SimonaConfig.Powerflow(
        maxSweepPowerDeviation = 1e-5,
        newtonraphson = SimonaConfig.Powerflow.Newtonraphson(
          epsilon = List(1e-12),
          iterations = 50,
        ),
        stopOnFailure = true,
      )
    ),
    simulationName = "EmServiceCoreSpec",
    time = SimonaConfig.Time(
      startDateTime = "2011-05-01T00:00:00Z",
      endDateTime = "2011-05-01T01:00:00Z",
    ),
  )

  private val startTime: ZonedDateTime = simonaConfig.time.simStartTime
  private val endTime: ZonedDateTime = simonaConfig.time.simEndTime

  "An EmServiceCore" should {
    // logger used by some methods
    given Logger = LoggerFactory.getLogger(classOf[EmServiceCore])
    given Power = Watts(1e-3)
    val scheduler = TestProbe[SchedulerMessage]("scheduler")

    "handle registration of parentless em agent correctly" in {
      val emptyCore = EmServiceCore(EmMode.BASE, scheduler.ref)

      val emAgent = TestProbe[EmAgent.Message]("emAgent").ref
      val emUuid = UUID.randomUUID()

      val updatedCore = emptyCore.handleRegistration(
        EmServiceRegistration(emAgent, emUuid, None, None)
      )

      updatedCore.uuidToAgent shouldBe Map(emUuid -> emAgent)
      updatedCore.emDataStore shouldBe ReceiveMultiDataMap.empty
      updatedCore.completions shouldBe ReceiveDataMap(Set(emUuid))
      updatedCore.uuidToInferior shouldBe Map.empty
      updatedCore.sendDataToExt shouldBe false
      updatedCore.canHandleSetPoints shouldBe false
      updatedCore.setPointOption shouldBe None
    }

    "handle registration of em agent with parent correctly" in {
      val emptyCore = EmServiceCore(EmMode.BASE, scheduler.ref)

      val emAgent = TestProbe[EmAgent.Message]("emAgent").ref
      val emUuid = UUID.randomUUID()

      val parentEmAgent = TestProbe[EmAgent.Message]("parentEmAgent").ref
      val parentEmUuid = UUID.randomUUID()

      val updatedCore = emptyCore.handleRegistration(
        EmServiceRegistration(
          emAgent,
          emUuid,
          Some(parentEmAgent),
          Some(parentEmUuid),
        )
      )

      updatedCore.uuidToAgent shouldBe Map(emUuid -> emAgent)
      updatedCore.emDataStore shouldBe ReceiveMultiDataMap.empty
      updatedCore.completions shouldBe ReceiveDataMap(Set.empty)
      updatedCore.uuidToInferior shouldBe Map(parentEmUuid -> Set(emUuid))
      updatedCore.sendDataToExt shouldBe false
      updatedCore.canHandleSetPoints shouldBe false
      updatedCore.setPointOption shouldBe None
    }

    "handle flex option request correctly" in {
      val emAgent = TestProbe[EmAgent.Message]("emAgent")
      val emUuid = UUID.randomUUID()

      val core = EmServiceCore(EmMode.BASE, scheduler.ref).handleRegistration(
        EmServiceRegistration(emAgent.ref, emUuid, None, None)
      )

      val flexRequests = new ProvideEmData(
        0L,
        Map(emUuid -> new FlexOptionRequest(emUuid, true)).asJava,
        Map.empty.asJava,
        Map.empty.asJava,
      )

      val (updatedCore, msgToExt) = core.handleExtMessage(0L, flexRequests)

      // the agent should receive a flex option request
      emAgent.expectMessage(FlexActivation(0L))

      // we should have no message for the external simulation
      msgToExt shouldBe None

      // check updated state of the core
      updatedCore.uuidToAgent shouldBe Map(emUuid -> emAgent.ref)
      updatedCore.emDataStore shouldBe ReceiveMultiDataMap(Set(emUuid))
      updatedCore.completions shouldBe ReceiveDataMap(Set(emUuid))
      updatedCore.uuidToInferior shouldBe Map.empty
      updatedCore.sendDataToExt shouldBe true // since we received a flex option request
      updatedCore.canHandleSetPoints shouldBe false
      updatedCore.setPointOption shouldBe None
    }

    "handle flex option request in case of communication correctly" in {
      val emAgent = TestProbe[EmAgent.Message]("emAgent")
      val emUuid = UUID.randomUUID()

      val core = EmServiceCore(EmMode.EM_COMMUNICATION, scheduler.ref)
        .handleRegistration(
          EmServiceRegistration(emAgent.ref, emUuid, None, None)
        )

      val flexRequests = new ProvideEmData(
        0L,
        Map(emUuid -> new FlexOptionRequest(emUuid, true)).asJava,
        Map.empty.asJava,
        Map.empty.asJava,
      )

      val (updatedCore, msgToExt) = core.handleExtMessage(0L, flexRequests)

      // the agent should receive a flex option request
      emAgent.expectMessage(FlexActivation(0L, true))

      // we should have no message for the external simulation
      msgToExt shouldBe None

      // check updated state of the core
      updatedCore.uuidToAgent shouldBe Map(emUuid -> emAgent.ref)
      updatedCore.emDataStore shouldBe ReceiveMultiDataMap(Set(emUuid))
      updatedCore.completions shouldBe ReceiveDataMap(Set(emUuid))
      updatedCore.uuidToInferior shouldBe Map.empty
      updatedCore.sendDataToExt shouldBe false
      updatedCore.canHandleSetPoints shouldBe false
      updatedCore.setPointOption shouldBe None
    }

    "handle em set point provision" in {
      val emAgent = TestProbe[EmAgent.Message]("emAgent")
      val emUuid = UUID.randomUUID()

      val core = EmServiceCore(EmMode.BASE, scheduler.ref).handleRegistration(
        EmServiceRegistration(emAgent.ref, emUuid, None, None)
      )

      val setPoints =
        Map(emUuid -> new SetPoint.AggregatedSetPoint(emUuid, 5.asKiloWatt))

      val setPointData = new ProvideEmData(
        0L,
        Map.empty.asJava,
        Map.empty.asJava,
        setPoints.asJava,
      )

      val (updatedCore, msgToExt) = core.handleExtMessage(0L, setPointData)

      // the agent should receive a flex option request
      // since the agent cannot handle the set point currently
      emAgent.expectMessage(FlexActivation(0L))

      // we should have no message for the external simulation
      msgToExt shouldBe None

      // check updated state of the core
      updatedCore.uuidToAgent shouldBe Map(emUuid -> emAgent.ref)
      updatedCore.emDataStore shouldBe ReceiveMultiDataMap(Set(emUuid))
      updatedCore.completions shouldBe ReceiveDataMap(Set(emUuid))
      updatedCore.uuidToInferior shouldBe Map.empty
      updatedCore.sendDataToExt shouldBe false // since we didn't receive a flex option request
      updatedCore.canHandleSetPoints shouldBe false
      updatedCore.setPointOption shouldBe Some(
        setPoints
      ) // save the set point data until we can handle it

      // handle flex options
      val (coreAfterFlexOptionProvision, _) =
        updatedCore.handleFlexResponse(
          0L,
          ProvideFlexOptions(
            emUuid,
            PowerLimitFlexOptions(zeroKW, zeroKW, zeroKW),
          ),
          Left(emUuid),
        )

      // the agent should receive the set point
      emAgent.expectMessageType[IssueFlexControl] match {
        case FlexibilityMessage.IssuePowerControl(tick, setPower) =>
          tick shouldBe 0L
          setPower should approximate(Kilowatts(5))
      }

      // we should have no message for the external simulation, since we have not received a request
      msgToExt shouldBe None

      // check updated state of the core
      coreAfterFlexOptionProvision.uuidToAgent shouldBe Map(
        emUuid -> emAgent.ref
      )
      coreAfterFlexOptionProvision.emDataStore shouldBe ReceiveMultiDataMap.empty // empty, since we received all flex options
      coreAfterFlexOptionProvision.completions shouldBe ReceiveDataMap(
        Set(emUuid)
      )
      coreAfterFlexOptionProvision.uuidToInferior shouldBe Map.empty
      coreAfterFlexOptionProvision.sendDataToExt shouldBe false // since we didn't receive a flex option request
      coreAfterFlexOptionProvision.canHandleSetPoints shouldBe true // since all agents have provided flex options
      coreAfterFlexOptionProvision.setPointOption shouldBe None // empty, since we handled the data
    }

    "handle em set point provision in case of communication correctly" in {
      val emAgent = TestProbe[EmAgent.Message]("emAgent")
      val emUuid = UUID.randomUUID()

      val core = EmServiceCore(EmMode.EM_COMMUNICATION, scheduler.ref)
        .handleRegistration(
          EmServiceRegistration(emAgent.ref, emUuid, None, None)
        )

      val setPoints =
        Map(emUuid -> new SetPoint.AggregatedSetPoint(emUuid, 5.asKiloWatt))

      val setPointData = new ProvideEmData(
        0L,
        Map.empty.asJava,
        Map.empty.asJava,
        setPoints.asJava,
      )

      val (updatedCore, msgToExt) = core.handleExtMessage(0L, setPointData)

      // the agent should receive a flex option request
      // since the agent cannot handle the set point currently
      emAgent.expectMessage(IssuePowerControl(0L, Kilowatts(5.0)))

      // we should have no message for the external simulation
      msgToExt shouldBe None

      // check updated state of the core
      updatedCore.uuidToAgent shouldBe Map(emUuid -> emAgent.ref)
      updatedCore.emDataStore shouldBe ReceiveMultiDataMap(Set.empty)
      updatedCore.completions shouldBe ReceiveDataMap(Set(emUuid))
      updatedCore.uuidToInferior shouldBe Map.empty
      updatedCore.sendDataToExt shouldBe false // since we didn't receive a flex option request
      updatedCore.canHandleSetPoints shouldBe false
      updatedCore.setPointOption shouldBe None
    }

    "handle flex requests correctly" in {
      val emAgent = TestProbe[EmAgent.Message]("emAgent")
      val emUuid = UUID.randomUUID()

      val core = EmServiceCore(EmMode.BASE, scheduler.ref).handleRegistration(
        EmServiceRegistration(emAgent.ref, emUuid)
      )

      val msg = IssueNoControl(0L)
      val (updatedCore, msgToExt) = core.handleFlexRequest(msg, emAgent.ref)

      // since we don't update the core
      updatedCore shouldBe core.copy(completions =
        core.completions.addExpectedKey(emUuid)
      )

      // we should have no message for the external simulation
      msgToExt shouldBe None

      // the core simply sends the message to the receiver
      emAgent.expectMessage(msg)
    }

    "handle communication with flex request message correctly" in {
      val emAgent = TestProbe[EmAgent.Message]("emAgent")
      val emUuid = UUID.randomUUID()
      val sender = UUID.randomUUID()
      val msgId = UUID.randomUUID()

      val core = EmServiceCore(EmMode.EM_COMMUNICATION, scheduler.ref)
        .handleRegistration(
          EmServiceRegistration(emAgent.ref, emUuid)
        )
      core.openMsg.add(msgId)

      val mapping = core.handleCommunicationMessage(
        0L,
        Seq(
          new EmCommunicationMessage(
            emUuid,
            sender,
            msgId,
            new FlexOptionRequest(emUuid),
          )
        ),
      )

      // the mapping should contain no data
      mapping shouldBe Map(emUuid -> 1)

      // the message id should be removed
      core.openMsg.isEmpty shouldBe true

      // the core sends the message to the em agent
      emAgent.expectMessage(FlexActivation(0L, true))
    }

    "handle communication with flex option message correctly" in {
      val emAgent = TestProbe[EmAgent.Message]("emAgent")
      val emUuid = UUID.randomUUID()
      val sender = UUID.randomUUID()
      val msgId = UUID.randomUUID()

      val core = EmServiceCore(EmMode.EM_COMMUNICATION, scheduler.ref)
        .handleRegistration(
          EmServiceRegistration(emAgent.ref, emUuid)
        )
      core.openMsg.add(msgId)

      val mapping = core.handleCommunicationMessage(
        0L,
        Seq(
          new EmCommunicationMessage(
            emUuid,
            sender,
            msgId,
            new ExtPowerLimitFlexOptions(
              emUuid,
              sender,
              0.asKiloWatt,
              (-5).asKiloWatt,
              5.asKiloWatt,
            ),
          )
        ),
      )

      // the mapping should contain no data
      mapping shouldBe Map(emUuid -> 1)

      // the message id should be removed
      core.openMsg.isEmpty shouldBe true

      // the core sends the message to the em agent
      emAgent.expectMessage(
        ProvideFlexOptions(
          sender,
          PowerLimitFlexOptions(Kilowatts(0d), Kilowatts(-5d), Kilowatts(5d)),
        )
      )
    }

    "handle communication with set point message correctly" in {
      val emAgent = TestProbe[EmAgent.Message]("emAgent")
      val emUuid = UUID.randomUUID()
      val sender = UUID.randomUUID()
      val msgId = UUID.randomUUID()

      val core = EmServiceCore(EmMode.EM_COMMUNICATION, scheduler.ref)
        .handleRegistration(
          EmServiceRegistration(emAgent.ref, emUuid)
        )
      core.openMsg.add(msgId)

      val mapping = core.handleCommunicationMessage(
        0L,
        Seq(
          new EmCommunicationMessage(
            emUuid,
            sender,
            msgId,
            new SetPoint.AggregatedSetPoint(emUuid, 2.asKiloWatt),
          )
        ),
      )

      // the mapping should contain no data
      mapping shouldBe Map(emUuid -> 0)

      // the message id should be removed
      core.openMsg.isEmpty shouldBe true

      // the core sends the message to the em agent
      emAgent.expectMessage(IssuePowerControl(0L, Kilowatts(2d)))
    }

    "An EmAgentState" should {
      "report and reset its state correctly" in {
        val state = EmServiceCore.EmAgentState()

        state.isWaitingForActivation shouldBe true
        state.isActivated shouldBe false
        state.isWaitingForInternal shouldBe false
        state.isWaitingForExtern shouldBe false
        state.isWaitingForSetPoint shouldBe false
        state.isWaitingForRelease shouldBe false
        state.sentDisaggregated shouldBe false

        state.setReceivedRequest(true)

        state.isWaitingForActivation shouldBe false
        state.isActivated shouldBe true
        state.isWaitingForInternal shouldBe true
        state.isWaitingForSetPoint shouldBe true
        state.sentDisaggregated shouldBe true

        state.setWaitingForInternal(false)
        state.isWaitingForInternal shouldBe false
        state.isWaitingForExtern shouldBe true

        state.setReceivedSetPoint()
        state.isWaitingForSetPoint shouldBe false
        state.isWaitingForInternal shouldBe true
        state.isWaitingForExtern shouldBe false

        state.setWaitingForRelease()
        state.isWaitingForRelease shouldBe true

        state.setReceivedRelease()
        state.isActivated shouldBe true
        state.isWaitingForRelease shouldBe false
        state.isWaitingForInternal shouldBe false

        state.clear()

        state.isWaitingForActivation shouldBe true
        state.isActivated shouldBe false
        state.isWaitingForInternal shouldBe false
        state.isWaitingForExtern shouldBe false
        state.isWaitingForSetPoint shouldBe false
        state.isWaitingForRelease shouldBe false
        state.sentDisaggregated shouldBe false
      }

      "track awaited flex options" in {
        val state = EmServiceCore.EmAgentState()
        val first = UUID.randomUUID()
        val second = UUID.randomUUID()
        val third = UUID.randomUUID()
        val fourth = UUID.randomUUID()

        state.addSendRequest(first)
        state.addSendRequest(second)

        state.getAwaited shouldBe Set(first, second)
        state.isWaitingForExtern shouldBe true

        state.handleReceivedFlexOption(first)
        state.getAwaited shouldBe Set(second)
        state.isWaitingForInternal shouldBe false

        state.handleReceivedFlexOption(second)
        state.getAwaited shouldBe Set.empty
        state.isWaitingForInternal shouldBe true

        state.addSendRequest(third)
        state.addSendRequest(fourth)

        state.handleReceivedFlexOptions(Seq(third))
        state.getAwaited shouldBe Set(fourth)
        state.isWaitingForInternal shouldBe false

        state.handleReceivedFlexOptions(Seq(fourth))
        state.getAwaited shouldBe Set.empty
        state.isWaitingForInternal shouldBe true
      }
    }
  }
}
