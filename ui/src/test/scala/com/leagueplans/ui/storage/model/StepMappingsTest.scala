package com.leagueplans.ui.storage.model

import com.leagueplans.codec.codecs.CodecSpec
import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.Step
import org.scalacheck.Gen
import org.scalatestplus.scalacheck.ScalaCheckDrivenPropertyChecks

final class StepMappingsTest extends CodecSpec with ScalaCheckDrivenPropertyChecks {
  "StepMappings" - {
    "encoding values to and decoding values from an expected encoding" in {
      val id1 = Step.ID.fromString("a")
      val id2 = Step.ID.fromString("b")
      val id3 = Step.ID.fromString("c")
      val id1Encoding = Encoder.encode(id1).getBytes

      testRoundTripSerialisation(
        StepMappings(Map(id1 -> List(id2, id3)), List(id1)),
        Decoder.decodeMessage,
        Array[Byte](0b100, 0b1001, 0b11, 0b1) ++ id1Encoding ++
          Array[Byte](0b1011, 0b1) ++ Encoder.encode(id2).getBytes ++
          Array[Byte](0b1011, 0b1) ++ Encoder.encode(id3).getBytes ++
          Array[Byte](0b1011, 0b1) ++ id1Encoding
      )
    }

    "reconciled" - {
      val List(a, b, c, d, e) = List("a", "b", "c", "d", "e").map(Step.ID.fromString): @unchecked

      "changes nothing if there are no faults" in {
        val mappings = StepMappings(Map(a -> List(c, b), b -> List.empty, c -> List(d), d -> List.empty, e -> List.empty), List(e, a))
        mappings.reconciled shouldEqual mappings
        StepMappings(Map.empty, List.empty).reconciled shouldEqual StepMappings(Map.empty, List.empty)
      }

      "keeps the first place of a step listed twice under one parent" in {
        StepMappings(Map(a -> List(b, c, b), b -> List.empty, c -> List.empty), List(a)).reconciled shouldEqual
          StepMappings(Map(a -> List(b, c), b -> List.empty, c -> List.empty), List(a))
      }

      "keeps the first place of a root listed twice" in {
        StepMappings(Map(a -> List.empty, b -> List.empty), List(a, b, a)).reconciled shouldEqual
          StepMappings(Map(a -> List.empty, b -> List.empty), List(a, b))
      }

      "keeps the first place in plan order of a step with two parents, along with its substeps" in {
        // In plan order, d comes first beneath b, though a lists it directly
        StepMappings(Map(a -> List(b, d), b -> List(d), d -> List(e), e -> List.empty), List(a)).reconciled shouldEqual
          StepMappings(Map(a -> List(b), b -> List(d), d -> List(e), e -> List.empty), List(a))
      }

      "adds a step that can't be reached, along with its substeps, after the other roots" in {
        // c is inside b, so only b becomes a root
        StepMappings(Map(a -> List.empty, b -> List(c), c -> List(d), d -> List.empty), List(a)).reconciled shouldEqual
          StepMappings(Map(a -> List.empty, b -> List(c), c -> List(d), d -> List.empty), List(a, b))
      }

      "leaves out a step that isn't listed anywhere and has no substeps" in {
        StepMappings(Map(a -> List.empty, b -> List.empty), List(a)).reconciled shouldEqual
          StepMappings(Map(a -> List.empty), List(a))
      }

      "gives every step a list of substeps" in {
        StepMappings(Map(a -> List(b)), List(a, c)).reconciled shouldEqual
          StepMappings(Map(a -> List(b), b -> List.empty, c -> List.empty), List(a, c))
      }

      "breaks a cycle without losing a step" in {
        StepMappings(Map(a -> List(b), b -> List(a, c), c -> List.empty), List(a)).reconciled shouldEqual
          StepMappings(Map(a -> List(b), b -> List(c), c -> List.empty), List(a))
        StepMappings(Map(a -> List.empty, b -> List(c), c -> List(b, d), d -> List.empty), List(a)).reconciled shouldEqual
          StepMappings(Map(a -> List.empty, b -> List(c), c -> List(d), d -> List.empty), List(a, b))
        StepMappings(Map(a -> List(a)), List.empty).reconciled shouldEqual
          StepMappings(Map(a -> List.empty), List(a))
      }

      "always gives a well-formed forest, holding every step that's listed or has substeps" in {
        val ids = List.tabulate(8)(i => Step.ID.fromString(i.toString))
        val idsGen = Gen.choose(0, 4).flatMap(Gen.listOfN(_, Gen.oneOf(ids)))
        val mappingsGen = for {
          parents <- Gen.someOf(ids)
          children <- Gen.listOfN(parents.size, idsGen)
          roots <- idsGen
        } yield StepMappings(parents.zip(children).toMap, roots)

        forAll(mappingsGen) { mappings =>
          val reconciled = mappings.reconciled
          val expected =
            mappings.roots.toSet ++ mappings.toChildren.values.flatten ++ mappings.toChildren.filter(_._2.nonEmpty).keys
          reconciled.toChildren.keySet shouldEqual expected
          val nodes = expected.map(id => id -> (id: String)).toMap
          Forest.validated(nodes, reconciled.toChildren, reconciled.roots).isRight shouldBe true
          reconciled.reconciled shouldEqual reconciled
        }
      }
    }
  }
}
