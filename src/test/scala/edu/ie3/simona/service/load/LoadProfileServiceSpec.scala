/*
 * © 2025. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.service.load

import com.typesafe.scalalogging.LazyLogging
import edu.ie3.datamodel.models.profile.{
  BdewStandardLoadProfile,
  PowerProfileKey,
}
import edu.ie3.simona.agent.participant.ParticipantAgent
import edu.ie3.simona.config.ConfigParams.BaseCsvParams
import edu.ie3.simona.config.InputConfig.LoadProfile.Datasource
import edu.ie3.simona.model.participant.load.MarkovLoadModel.MarkovLoadFactoryData
import edu.ie3.simona.model.participant.load.ProfileLoadModel.ProfileLoadFactoryData
import edu.ie3.simona.ontology.messages.SchedulerMessage.{
  Completion,
  ScheduleActivation,
}
import edu.ie3.simona.ontology.messages.ServiceMessage.*
import edu.ie3.simona.ontology.messages.{Activation, SchedulerMessage}
import edu.ie3.simona.scheduler.ScheduleLock
import edu.ie3.simona.service.Data.SecondaryData.{
  LoadDataFunction,
  MarkovDataFunction,
  SecondarySeriesData,
}
import edu.ie3.simona.service.DataTimeType
import edu.ie3.simona.service.load.LoadProfileService.InitLoadProfileServiceStateData
import edu.ie3.simona.test.common.TestSpawnerTyped
import edu.ie3.simona.test.helper.TestResourceHelper
import edu.ie3.simona.config.InputConfig.{Grid, GridDatasource}
import edu.ie3.simona.config.OutputConfig.Base
import edu.ie3.simona.config.{InputConfig, OutputConfig, SimonaConfig}
import edu.ie3.simona.util.SimonaConstants.INIT_SIM_TICK
import org.apache.pekko.actor.testkit.typed.scaladsl.{
  ScalaTestWithActorTestKit,
  TestProbe,
}
import org.scalatest.PrivateMethodTester
import org.scalatest.wordspec.AnyWordSpecLike
import squants.energy.{KilowattHours, Kilowatts, Watts}
import squants.time.Hours

import scala.language.implicitConversions

class LoadProfileServiceSpec
    extends ScalaTestWithActorTestKit
    with AnyWordSpecLike
    with PrivateMethodTester
    with LazyLogging
    with TestSpawnerTyped
    with TestResourceHelper {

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
    simulationName = "LoadProfileServiceSpec",
    time = SimonaConfig.Time(
      startDateTime = "2011-05-01T00:00:00Z",
      endDateTime = "2011-05-01T01:00:00Z",
    ),
  )

  private val sourceDefinition: Datasource = Datasource()

  private val invalidLoadProfile: PowerProfileKey = new PowerProfileKey(
    "invalid"
  )

  private val scheduler = TestProbe[SchedulerMessage]("scheduler")

  private val agent1 = TestProbe[ParticipantAgent.Message]("agent")
  private val agent2 = TestProbe[ParticipantAgent.Message]("agent2")

  "A load profile service" should {

    val serviceKey =
      ScheduleLock.singleKey(TSpawner, scheduler.ref, INIT_SIM_TICK)
    // lock activation scheduled
    scheduler.expectMessageType[ScheduleActivation]
    val loadProfileService = testKit.spawn(
      LoadProfileService(
        scheduler.ref,
        InitLoadProfileServiceStateData(
          sourceDefinition,
          simonaConfig.time.simStartTime,
        ),
        serviceKey,
      )
    )

    "send correct schedule message after initialisation" in {
      scheduler.expectMessage(
        ScheduleActivation(loadProfileService, 0L, Some(serviceKey))
      )
    }

    "announce failed load profile registration on invalid load profile" in {
      loadProfileService ! SecondaryServiceRegistrationMessage(
        agent1.ref,
        DataTimeType.Current,
        invalidLoadProfile,
      )

      agent1.expectMessage(RegistrationFailedMessage(loadProfileService))
    }

    "announce, that a load profile is registered" in {
      /* The successful registration stems from the test above */
      loadProfileService ! SecondaryServiceRegistrationMessage(
        agent1.ref,
        DataTimeType.Current,
        BdewStandardLoadProfile.G0.getKey,
      )

      agent1.expectMessage(
        RegistrationSuccessfulMessage(
          loadProfileService,
          0L,
          Some(
            ProfileLoadFactoryData(
              Some(Watts(240.4)),
              Some(KilowattHours(1000)),
            )
          ),
        )
      )
    }

    "announce, that a valid coordinate is registered for forecast data" in {
      loadProfileService ! SecondaryServiceRegistrationMessage(
        agent2.ref,
        DataTimeType.CurrentAndForecast(
          forecastLength = Hours(6),
          forecastResolution = Hours(1),
        ),
        BdewStandardLoadProfile.H0.getKey,
      )

      agent2.expectMessage(
        RegistrationSuccessfulMessage(
          loadProfileService,
          0L,
          Some(
            ProfileLoadFactoryData(
              Some(Watts(268.6)),
              Some(KilowattHours(1000)),
            )
          ),
        )
      )

      agent1.expectNoMessage()
    }

    "recognize that agent is already registered" in {
      loadProfileService ! SecondaryServiceRegistrationMessage(
        agent1.ref,
        DataTimeType.Current,
        BdewStandardLoadProfile.G0.getKey,
      )

      agent1.expectNoMessage()
      agent2.expectNoMessage()
    }

    "send out correct load profile information upon activity start trigger and request the triggering for the next tick" in {
      /* Send out an activity start trigger as the scheduler */
      loadProfileService ! Activation(0)

      val activationMsg = scheduler.expectMessageType[Completion]
      activationMsg.newTick shouldBe Some(900)

      agent1.expectMessageType[DataProvision] match {
        case DataProvision(tick, serviceRef, data, nextTick) =>
          tick shouldBe 0L
          serviceRef shouldBe loadProfileService
          data match {
            case LoadDataFunction(powerFunc) =>
              powerFunc() shouldBe Kilowatts(0.0683)
            case unexpected =>
              fail(s"Received unexpected data $unexpected")
          }
          nextTick shouldBe Some(900L)
      }

      agent2.expectMessageType[DataProvision] match {
        case DataProvision(tick, serviceRef, data, nextTick) =>
          tick shouldBe 0L
          serviceRef shouldBe loadProfileService
          data match {
            case SecondarySeriesData(series) =>
              series.size shouldBe 7
            case unexpected =>
              fail(s"Received unexpected data $unexpected")
          }
          nextTick shouldBe Some(900L)
      }

    }

    "sends out correct load profile information when triggered again" in {
      /* Send out an activity start trigger as the scheduler */
      loadProfileService ! Activation(900)

      val activationMsg = scheduler.expectMessageType[Completion]
      activationMsg.newTick shouldBe Some(1800)

      agent1.expectMessageType[DataProvision] match {
        case DataProvision(tick, serviceRef, data, nextTick) =>
          tick shouldBe 900L
          serviceRef shouldBe loadProfileService
          data match {
            case LoadDataFunction(powerFunc) =>
              powerFunc() shouldBe Kilowatts(0.0665)
            case unexpected =>
              fail(s"Received unexpected data $unexpected")
          }
          nextTick shouldBe Some(1800L)
      }

    }
  }

  "A load profile service with Markov load profiles" should {

    val markovScheduler = TestProbe[SchedulerMessage]("markovScheduler")
    val markovAgent = TestProbe[ParticipantAgent.Message]("markovAgent")
    val forecastAgent = TestProbe[ParticipantAgent.Message]("forecastAgent")

    val markovKey = new PowerProfileKey("test", PowerProfileKey.Type.MARKOV)

    val markovSourceDefinition = Datasource(csvParams =
      Some(
        BaseCsvParams(
          ",",
          getResourcePath("_it").toString,
          isHierarchic = false,
        )
      )
    )

    val serviceKey =
      ScheduleLock.singleKey(TSpawner, markovScheduler.ref, INIT_SIM_TICK)
    // lock activation scheduled
    markovScheduler.expectMessageType[ScheduleActivation]
    val loadProfileService = testKit.spawn(
      LoadProfileService(
        markovScheduler.ref,
        InitLoadProfileServiceStateData(
          markovSourceDefinition,
          simonaConfig.time.simStartTime,
        ),
        serviceKey,
      )
    )

    "send correct schedule message after initialisation" in {
      markovScheduler.expectMessage(
        ScheduleActivation(loadProfileService, 0L, Some(serviceKey))
      )
    }

    "announce, that a Markov load profile is registered" in {
      loadProfileService ! SecondaryServiceRegistrationMessage(
        markovAgent.ref,
        DataTimeType.Current,
        markovKey,
      )

      markovAgent.expectMessageType[RegistrationSuccessfulMessage] match {
        case RegistrationSuccessfulMessage(
              serviceRef,
              firstDataTick,
              Some(
                MarkovLoadFactoryData(maxPower, energyScaling, resolution, _)
              ),
            ) =>
          serviceRef shouldBe loadProfileService
          firstDataTick shouldBe 0L
          maxPower shouldBe Some(Kilowatts(4d))
          energyScaling.isDefined shouldBe true
          resolution shouldBe 900L

        case unexpected =>
          fail(s"Received unexpected message $unexpected")
      }
    }

    "announce failed registration for forecasts of a Markov load profile" in {
      loadProfileService ! SecondaryServiceRegistrationMessage(
        forecastAgent.ref,
        DataTimeType.CurrentAndForecast(
          forecastLength = Hours(6),
          forecastResolution = Hours(1),
        ),
        markovKey,
      )

      forecastAgent.expectMessage(RegistrationFailedMessage(loadProfileService))
    }

    "send out Markov load profile information upon activity start trigger" in {
      loadProfileService ! Activation(0)

      val activationMsg = markovScheduler.expectMessageType[Completion]
      activationMsg.newTick shouldBe Some(900)

      markovAgent.expectMessageType[DataProvision] match {
        case DataProvision(tick, serviceRef, data, nextTick) =>
          tick shouldBe 0L
          serviceRef shouldBe loadProfileService
          data match {
            case MarkovDataFunction(stepFunction) =>
              // the function is bound to the time of the current tick
              val expectedFunction = LoadProfileStore(markovSourceDefinition)
                .markovEntryFunc(simonaConfig.time.simStartTime, markovKey)

              Seq((0, 42L), (1, 42L), (1, 7L)).foreach {
                case (previousState, seed) =>
                  stepFunction(previousState, seed) shouldBe expectedFunction(
                    previousState,
                    seed,
                  )
              }

            case unexpected =>
              fail(s"Received unexpected data $unexpected")
          }
          nextTick shouldBe Some(900L)
      }

      forecastAgent.expectNoMessage()
    }
  }
}
