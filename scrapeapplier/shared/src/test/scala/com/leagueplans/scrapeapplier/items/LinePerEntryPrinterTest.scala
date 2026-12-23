package com.leagueplans.scrapeapplier.items

import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.EncoderOps
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class LinePerEntryPrinterTest extends AnyFreeSpec with Matchers {
  private val bucket = Json.obj("name" -> "Bucket".asJson, "images" -> List(1, 5).asJson)
  private val spade = Json.obj("name" -> "Spade".asJson, "images" -> List(1).asJson)

  "LinePerEntryPrinter" - {
    "puts each entry of a list on its own line" in {
      LinePerEntryPrinter.print(List(bucket, spade)) shouldBe
        """[
          |{"name":"Bucket","images":[1,5]},
          |{"name":"Spade","images":[1]}
          |]
          |""".stripMargin.replace("\r\n", "\n")
    }

    "puts each entry of a list inside an object on its own line" in {
      LinePerEntryPrinter.print(Json.obj("nextID" -> 12.asJson, "items" -> List(bucket, spade).asJson)) shouldBe
        """{
          |"nextID":12,
          |"items":[
          |{"name":"Bucket","images":[1,5]},
          |{"name":"Spade","images":[1]}
          |]
          |}
          |""".stripMargin.replace("\r\n", "\n")
    }

    "keeps empty lists and objects on one line" in {
      LinePerEntryPrinter.print(List.empty[Int]) shouldBe "[]\n"
      LinePerEntryPrinter.print(Json.obj()) shouldBe "{}\n"
      LinePerEntryPrinter.print(Json.obj("items" -> Json.arr())) shouldBe "{\n\"items\":[]\n}\n"
    }

    "changes nothing about what's read" in {
      val json =
        Json.obj(
          "a \"quoted\"\nname" -> List("line\nbreak", "comma, [bracket] {brace}").asJson,
          "nested" -> Json.obj("list" -> List(1, 2).asJson),
          "nothing" -> Json.Null
        )

      parse(LinePerEntryPrinter.print(json)) shouldBe Right(json)
    }
  }
}
