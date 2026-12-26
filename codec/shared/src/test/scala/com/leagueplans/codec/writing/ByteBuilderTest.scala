package com.leagueplans.codec.writing

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ByteBuilderTest extends AnyFreeSpec with Matchers {
  private def build(f: ByteBuilder => Unit): List[Int] = {
    val builder = ByteBuilder()
    f(builder)
    builder.result().toList.map(_ & 0xff)
  }

  private val hundredBytes = Array.tabulate(100)(_.toByte)

  "ByteBuilder" - {
    "starts empty" in {
      build(_ => ()) shouldBe List.empty
    }

    "adds to the end, however much there is" in {
      build { builder =>
        builder.addOne(1)
        builder.addAll(hundredBytes)
        builder.addAll(Array.empty)
        builder.addAll(hundredBytes)
        builder.addOne(2)
        (builder.length shouldBe 202): Unit
      } shouldBe List(1) ++ (0 until 100) ++ (0 until 100) ++ List(2)
    }

    "writes varints seven bits at a time, least significant first" in {
      List(
        0L -> List(0x00),
        127L -> List(0x7f),
        128L -> List(0x80, 0x01),
        16383L -> List(0xff, 0x7f),
        16384L -> List(0x80, 0x80, 0x01),
        -1L -> (List.fill(9)(0xff) :+ 0x01)
      ).foreach((value, expected) => withClue(value)(build(_.addVarint(value)) shouldBe expected))
    }

    "puts a varint before what's already written, moving the rest along" in {
      build { builder =>
        builder.addAll(Array(1, 2, 3))
        builder.insertVarint(1, 300)
        builder.addOne(4)
        (builder.length shouldBe 6): Unit
      } shouldBe List(1, 0xac, 0x02, 2, 3, 4)
    }

    "makes room for a varint put before what's written" in {
      (60 to 70).foreach { size =>
        val bytes = Array.fill[Byte](size)(7)
        withClue(size)(build { builder =>
          builder.addAll(bytes)
          builder.insertVarint(0, 128)
        } shouldBe List(0x80, 0x01) ++ List.fill(size)(7))
      }
    }
  }
}
