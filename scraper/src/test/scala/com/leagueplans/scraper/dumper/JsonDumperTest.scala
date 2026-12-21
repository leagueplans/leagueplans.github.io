package com.leagueplans.scraper.dumper

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.Files

final class JsonDumperTest extends AnyFreeSpec with Matchers {
  "JsonDumper" - {
    "writes UTF-8, whatever the platform's default encoding" in {
      val directory = Files.createTempDirectory("json-dumper")
      val target = directory.resolve("places.json")
      try {
        JsonDumper.make[String](target).flatMap(_.dump("Prison of Ræun")).get
        Files.readAllBytes(target) shouldBe "\"Prison of Ræun\"".getBytes(StandardCharsets.UTF_8)
      } finally {
        Files.deleteIfExists(target)
        Files.delete(directory)
      }
    }
  }
}
