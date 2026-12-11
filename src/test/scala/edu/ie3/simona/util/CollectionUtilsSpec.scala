/*
 * © 2020. TU Dortmund University,
 * Institute of Energy Systems, Energy Efficiency and Energy Economics,
 * Research group Distribution grid planning and operation
 */

package edu.ie3.simona.util

import edu.ie3.simona.test.common.UnitSpec
import edu.ie3.simona.util.CollectionUtils.*
import squants.Each
import squants.Dimensionless

import scala.jdk.CollectionConverters.ListHasAsScala

class CollectionUtilsSpec extends UnitSpec {

  "The collection utils are capable" should {
    "of detecting duplicate entries in a list" in {
      val input = List("a", "b", "c", "d", "b")
      isUniqueList(input) shouldBe false
    }

    "of detecting lists with unique entries" in {
      val input = List("a", "b", "c", "d", "e")
      isUniqueList(input) shouldBe true
    }

    "of detecting duplicates with listHasDuplicates" in {
      listHasDuplicates(List("a", "b", "c", "b")) shouldBe true
      listHasDuplicates(List("a", "b", "c")) shouldBe false
      listHasDuplicates(List.empty[String]) shouldBe false
    }

    "of creating an empty option map for the given keys" in {
      val input = Map(
        "first" -> List("a", "b"),
        "second" -> List("c"),
      )

      emptyOptionMap[String, String, Int](input) shouldBe Map(
        "first" -> Map("a" -> None, "b" -> None),
        "second" -> Map("c" -> None),
      )
    }

    "of converting nested collections to Java collections" in {
      val input = Map("key" -> List("a", "b"))

      val result = input.asJava
      
      result.isInstanceOf[java.util.Map[?, ?]] shouldBe true
      result.get("key").isInstanceOf[java.util.List[?]] shouldBe true
      result.get("key").asScala.toList shouldBe List("a", "b")
    }

    "of computing the closest key-value pairs, given a map and a key" in {
      val map = Map.from(
        List(
          (Each(1d), Each(2d)),
          (Each(2d), Each(4d)),
          (Each(3d), Each(8d)),
        )
      )

      def returnedSequence1: Seq[
        (Dimensionless, Dimensionless)
      ] = closestKeyValuePairs(map, Each(1.5))
      def returnedSequence2: Seq[
        (Dimensionless, Dimensionless)
      ] = closestKeyValuePairs(map, Each(2.5))
      def returnedSequence3: Seq[
        (Dimensionless, Dimensionless)
      ] = closestKeyValuePairs(map, Each(3d))

      returnedSequence1 shouldBe Seq(
        (Each(1d), Each(2d)),
        (Each(2d), Each(4d)),
      )
      returnedSequence2 shouldBe Seq(
        (Each(2d), Each(4d)),
        (Each(3d), Each(8d)),
      )
      returnedSequence3 shouldBe Seq((Each(3d), Each(8d)))
    }
  }
}
