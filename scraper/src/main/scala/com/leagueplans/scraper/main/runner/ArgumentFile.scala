package com.leagueplans.scraper.main.runner

import com.leagueplans.common.model.GameMaps
import com.leagueplans.scraper.main.CommandLineArgs
import com.leagueplans.scraper.maps.MapSheets
import io.circe.Decoder
import io.circe.parser.decode
import zio.{Task, Trace, ZIO}

import java.nio.file.{Files, Path}
import scala.util.Try

/** Reads the JSON files that arguments name */
private[runner] object ArgumentFile {
  def read[T : Decoder](args: CommandLineArgs, name: String)(using Trace): Task[T] =
    for {
      path <- ZIO.fromTry(args.get(name)(path => Try(Path.of(path))))
      contents <- ZIO.attemptBlocking(Files.readString(path))
      value <- ZIO.fromEither(decode[T](contents)).mapError(IllegalArgumentException(s"$path could not be understood", _))
    } yield value

  /** The `game-maps` argument names the file that says how the game's maps are put together. It's made
    * along with our own map's tiles. */
  def readMapSheets(args: CommandLineArgs)(using Trace): Task[MapSheets] =
    read[GameMaps](args, "game-maps").map(file => MapSheets(file.maps))
}
