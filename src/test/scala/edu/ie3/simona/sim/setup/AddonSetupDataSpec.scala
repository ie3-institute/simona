/*
 * © 2025. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.sim.setup

import edu.ie3.datamodel.models.value.Value
import edu.ie3.simona.api.data.connection.ExtPrimaryDataConnection
import edu.ie3.simona.event.listener.ResultListener
import edu.ie3.simona.service.em.ExtEmDataService
import edu.ie3.simona.service.ev.ExtEvDataService
import edu.ie3.simona.service.primary.ExtPrimaryServiceWorker
import edu.ie3.simona.service.results.ExtResultProvider
import edu.ie3.simona.test.common.UnitSpec
import org.apache.pekko.actor.testkit.typed.scaladsl.{
  ScalaTestWithActorTestKit,
  TestProbe,
}

import java.util.UUID
import scala.jdk.CollectionConverters.MapHasAsJava

class AddonSetupDataSpec extends ScalaTestWithActorTestKit with UnitSpec {

  "An AddonSetupData" should {

    val emptyMapInput = Map.empty[UUID, Class[? <: Value]].asJava

    "be updated with an ExtPrimaryDataConnection correctly" in {
      val extSimSetupData = AddonSetupData.apply

      val connection = new ExtPrimaryDataConnection(emptyMapInput)
      val primaryRef =
        TestProbe[ExtPrimaryServiceWorker.Message]("primary_service").ref

      val updated =
        extSimSetupData.updatePrimaryDataService(connection, primaryRef)

      updated.extSimAdapters shouldBe empty
      updated.primaryDataServices shouldBe Seq((connection, primaryRef))
      updated.emDataService shouldBe None
      updated.evDataService shouldBe None
      updated.resultListeners shouldBe empty
      updated.resultProviders shouldBe empty
    }

    "be updated with multiple ExtPrimaryDataConnections correctly" in {
      val extSimSetupData = AddonSetupData.apply

      val connection1 = new ExtPrimaryDataConnection(emptyMapInput)
      val primaryRef1 =
        TestProbe[ExtPrimaryServiceWorker.Message]("primary_service1").ref

      val connection2 = new ExtPrimaryDataConnection(emptyMapInput)
      val primaryRef2 =
        TestProbe[ExtPrimaryServiceWorker.Message]("primary_service2").ref

      val updated = extSimSetupData
        .updatePrimaryDataService(connection1, primaryRef1)
        .updatePrimaryDataService(connection2, primaryRef2)

      updated.extSimAdapters shouldBe empty
      updated.primaryDataServices shouldBe Seq(
        (connection1, primaryRef1),
        (connection2, primaryRef2),
      )
      updated.emDataService shouldBe None
      updated.evDataService shouldBe None
      updated.resultListeners shouldBe empty
      updated.resultProviders shouldBe empty
    }

    "be updated with external input data connections correctly" in {
      val extSimSetupData = AddonSetupData.apply

      val primaryConnection = new ExtPrimaryDataConnection(emptyMapInput)
      val primaryRef =
        TestProbe[ExtPrimaryServiceWorker.Message]("primary_service").ref

      val primaryUpdated =
        extSimSetupData.updatePrimaryDataService(primaryConnection, primaryRef)

      primaryUpdated.primaryDataServices shouldBe Seq(
        (primaryConnection, primaryRef)
      )
      primaryUpdated.emDataService shouldBe None
      primaryUpdated.evDataService shouldBe None

      val evRef = TestProbe[ExtEvDataService.Message]("ev_service").ref

      val evUpdated = extSimSetupData.updateEvDataService(evRef)

      evUpdated.primaryDataServices shouldBe empty
      evUpdated.evDataService shouldBe Some(evRef)
      evUpdated.emDataService shouldBe None

      val emRef = TestProbe[ExtEmDataService.Message]("em_service").ref

      val emUpdated = extSimSetupData.updateEmDataService(emRef)

      emUpdated.primaryDataServices shouldBe empty
      emUpdated.evDataService shouldBe None
      emUpdated.emDataService shouldBe Some(emRef)
    }

    "be updated with a result provider correctly" in {
      val extSimSetupData = AddonSetupData.apply

      val resultServiceProxyRef =
        TestProbe[ExtResultProvider.Message]("resultServiceProxy").ref

      val updated =
        extSimSetupData.updateResultProvider(resultServiceProxyRef)

      updated.extSimAdapters shouldBe empty
      updated.primaryDataServices shouldBe empty
      updated.emDataService shouldBe None
      updated.evDataService shouldBe None
      updated.resultListeners shouldBe empty
      updated.resultProviders shouldBe Seq(resultServiceProxyRef)
    }

    "be updated with multiple different connections correctly" in {
      val extSimSetupData = AddonSetupData.apply

      val primaryConnection = new ExtPrimaryDataConnection(emptyMapInput)
      val primaryRef =
        TestProbe[ExtPrimaryServiceWorker.Message]("primary_service").ref

      val evRef = TestProbe[ExtEvDataService.Message]("ev_service").ref

      val emRef = TestProbe[ExtEmDataService.Message]("em_service").ref

      val resultServiceProxyRef =
        TestProbe[ExtResultProvider.Message]("resultServiceProxy").ref

      val updated = extSimSetupData
        .updatePrimaryDataService(primaryConnection, primaryRef)
        .updateEmDataService(emRef)
        .updateEvDataService(evRef)
        .updateResultProvider(resultServiceProxyRef)

      updated.extSimAdapters shouldBe empty
      updated.primaryDataServices shouldBe Seq(
        (primaryConnection, primaryRef)
      )
      updated.emDataService shouldBe Some(emRef)
      updated.evDataService shouldBe Some(evRef)
      updated.resultListeners shouldBe empty
      updated.resultProviders shouldBe Seq(resultServiceProxyRef)
    }

    "return evDataService correctly" in {
      val evRef = TestProbe[ExtEvDataService.Message]("ev_service").ref

      val cases = Table(
        ("extSimSetupData", "expectedService"),
        (AddonSetupData.apply.updateEvDataService(evRef), Some(evRef)),
        (AddonSetupData.apply, None),
      )

      forAll(cases) { (extSimSetupData, expectedService) =>
        extSimSetupData.evDataService shouldBe expectedService
      }
    }

    "return emDataService correctly" in {
      val emRef = TestProbe[ExtEmDataService.Message]("em_service").ref

      val cases = Table(
        ("extSimSetupData", "expectedService"),
        (
          AddonSetupData.apply.updateEmDataService(emRef),
          Some(emRef),
        ),
        (AddonSetupData.apply, None),
      )

      forAll(cases) { (extSimSetupData, expectedService) =>
        extSimSetupData.emDataService shouldBe expectedService
      }
    }

    "be updated with a result listener correctly" in {
      val listenerRef = TestProbe[ResultListener.Message]("result_listener").ref

      val updated = AddonSetupData.apply.updateResultListener(listenerRef)

      updated.resultListeners shouldBe Seq(listenerRef)
    }

  }
}
