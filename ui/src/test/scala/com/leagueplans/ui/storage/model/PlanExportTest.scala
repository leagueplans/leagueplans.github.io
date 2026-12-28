package com.leagueplans.ui.storage.model

import com.leagueplans.codec.codecs.CodecSpec
import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.codec.{BinaryString, Encoding, FieldNumber, MapEquality}
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.ui.testutils.readFile
import org.scalactic.Equality

final class PlanExportTest extends CodecSpec {
  private val stepsEquality = MapEquality[Step.ID, Encoding](using encodingEquality)

  private given Equality[PlanExport] = {
    case (a: PlanExport, b: PlanExport) =>
      encodingEquality.areEqual(a.metadata, b.metadata) &&
        encodingEquality.areEqual(a.settings, b.settings) &&
        encodingEquality.areEqual(a.mappings, b.mappings) &&
        stepsEquality.areEqual(a.steps, b.steps) &&
        a.completion.size == b.completion.size &&
        a.completion.zip(b.completion).forall(encodingEquality.areEqual(_, _))

    case (_, _) => false
  }

  "PlanExport" - {
    "encoding values to and decoding values from an expected encoding" - {
      val metadata = Encoding.I32(3.2f)
      val settings = Encoding.Len(Array(0b10110, 0b101))
      val mappings = Encoding.I64(56.7)
      val stepID = Step.ID.fromString("id")
      val stepEncoding = Encoding.Message(Map(FieldNumber(2) -> List(Encoding.Varint(BinaryString(11)))))

      val completion = Encoding.Message(Map(FieldNumber(0) -> List(Encoder.encode(stepID))))
      val withoutCompletion =
        Array[Byte](0b10) ++ metadata.getBytes ++
          Array[Byte](0b1011, 0b10) ++ settings.getBytes ++
          Array[Byte](0b10001) ++ mappings.getBytes ++
          Array[Byte](0b11100, 0b1000, 0b11, 0b10) ++ Encoder.encode(stepID).getBytes ++
          Array[Byte](0b1100, 0b10) ++ stepEncoding.getBytes

      "with no steps done, as in files from before that was saved" in testRoundTripSerialisation(
        PlanExport(metadata, settings, mappings, Map(stepID -> stepEncoding)),
        Decoder.decodeMessage,
        withoutCompletion
      )

      "with some steps done" in testRoundTripSerialisation(
        PlanExport(metadata, settings, mappings, Map(stepID -> stepEncoding), Some(completion)),
        Decoder.decodeMessage,
        withoutCompletion ++ Array[Byte](0b100100, 0b100) ++ completion.getBytes
      )
    }

    "can leave out which steps are done" in {
      val part = Encoding.I32(1)
      val plan = PlanExport(part, part, part, Map.empty)
      plan.copy(completion = Some(part)).withoutCompletion shouldBe plan
    }

    "is damaged" - {
      def read(name: String): PlanExport =
        Decoder.decodeMessage[PlanExport](
          readFile(s"ui/src/test/resources/migration-samples/$name.plan").get
        ).fold(throw _, identity)

      "if any of its files is only the bytes it holds" in {
        val plan = read("V10/gain-exp/after")
        val damaged = Encoding.Len(Array[Byte](3, 5, 1))
        plan.copy(metadata = damaged).isDamaged shouldBe true
        plan.copy(settings = damaged).isDamaged shouldBe true
        plan.copy(mappings = damaged).isDamaged shouldBe true
        plan.steps.keys.foreach(id => plan.copy(steps = plan.steps + (id -> damaged)).isDamaged shouldBe true)
      }

      "unless all of them could be parsed, whichever version saved it" in {
        List(
          "V2/empty/before", "V3/leagues-2/before", "V4/crystal-of-memories/before", "V5/single-step/before",
          "V7/removed-items/before", "V8/removed-quest/before", "V9/item-quantities/before",
          "V10/gain-exp/before", "V10/gain-exp/after"
        ).foreach(name => withClue(s"$name: ")(read(name).isDamaged shouldBe false))
      }
    }
  }
}
