package com.leagueplans.scraper.dumper

import io.circe.Encoder
import io.circe.syntax.EncoderOps

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.util.Try

object JsonDumper {
  def make[T : Encoder](target: Path): Try[JsonDumper[T]] =
    Try(Files.createFile(target)).map(JsonDumper(_))
}

final class JsonDumper[T : Encoder](target: Path) {
  def dump(data: T): Try[Unit] =
    Try {
      // Not the platform's default, which on Windows isn't UTF-8
      Files.write(target, data.asJson.noSpaces.getBytes(StandardCharsets.UTF_8))
      ()
    }
}
