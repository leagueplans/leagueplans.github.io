package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.Place
import com.leagueplans.ui.dom.planning.map.MapFile.State
import com.raquo.airstream.ownership.ManualOwner
import io.circe.Json
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future, Promise}

final class MapFileTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  /** A file whose requests are answered when told to, in turn, and which goes by a clock set by hand */
  private final class Answers[T] {
    var time = 0.0
    val requests = mutable.ListBuffer.empty[Promise[Option[T]]]
    val file: MapFile[T] = MapFile(
      () => {
        val request = Promise[Option[T]]()
        requests += request
        request.future
      },
      () => time
    )
  }

  "MapFile" - {
    "is asked for once, however often it's needed while it's being fetched" in {
      val answers = Answers[Int]()
      val (first, second) = (answers.file.load(), answers.file.load())
      answers.file.loadOnce()
      answers.requests.size shouldBe 1
      answers.requests.head.success(Some(5))
      first.zip(second).map(_ shouldBe (Some(5), Some(5)))
    }

    "is kept once it has loaded" in {
      val answers = Answers[Int]()
      val loading = answers.file.load()
      answers.requests.head.success(Some(5))
      loading.flatMap(_ => answers.file.load()).map { result =>
        result shouldBe Some(5)
        answers.file.loaded shouldBe Some(5)
        answers.requests.size shouldBe 1
      }
    }

    "isn't asked for again by what only wants it asked for once" in {
      val answers = Answers[Int]()
      answers.file.loadOnce()
      val failing = answers.file.load()
      answers.requests.head.success(None)
      failing.map { _ =>
        answers.time = MapFile.retryDelay.toMillis.toDouble
        answers.file.loadOnce()
        answers.requests.size shouldBe 1
      }
    }

    "is asked for again only when it's next needed, if it couldn't be had" in {
      val answers = Answers[Int]()
      val states = mutable.ListBuffer.empty[State[Int]]
      val owner = ManualOwner()
      answers.file.state.foreach(states.addOne(_): Unit)(using owner)
      val failing = answers.file.load()
      answers.requests.head.failure(RuntimeException("The connection was lost"))
      for {
        failed <- failing
        // Finding that it failed doesn't ask for it again
        _ = answers.file.loadOnce()
        _ = answers.requests.size shouldBe 1
        _ = answers.time += MapFile.retryDelay.toMillis
        retrying = answers.file.load()
        _ = answers.requests(1).success(Some(5))
        result <- retrying
      } yield {
        owner.killSubscriptions()
        (failed, result) shouldBe (None, Some(5))
        states.toList shouldBe List(
          State.Missing(failed = false, loading = false),
          State.Missing(failed = false, loading = true),
          State.Missing(failed = true, loading = false),
          State.Missing(failed = true, loading = true),
          State.Loaded(5)
        )
      }
    }

    "isn't asked for again until a while after it last failed" in {
      val answers = Answers[Int]()
      val waitMillis = MapFile.retryDelay.toMillis.toDouble
      val failing = answers.file.load()
      // It's the failure that's waited on, not the request
      answers.time = 60_000
      answers.requests.head.success(None)
      for {
        _ <- failing
        _ = answers.time += waitMillis - 1
        tooSoon <- answers.file.load()
        _ = tooSoon shouldBe None
        _ = answers.requests.size shouldBe 1
        _ = answers.time += 1
        failingAgain = answers.file.load()
        _ = answers.requests.size shouldBe 2
        _ = answers.requests(1).success(None)
        _ <- failingAgain
        _ <- answers.file.load()
      } yield answers.requests.size shouldBe 2
    }

    "is asked for straight after failing if forced, but not while it's being fetched" in {
      val answers = Answers[Int]()
      val failing = answers.file.load()
      answers.requests.head.success(None)
      for {
        _ <- failing
        (retrying, joining) = (answers.file.load(force = true), answers.file.load(force = true))
        // Needing it meanwhile gives what the forced request finds
        needing = answers.file.load()
        _ = answers.requests.size shouldBe 2
        _ = answers.requests(1).success(Some(5))
        results <- Future.sequence(List(retrying, joining, needing))
      } yield results shouldBe List.fill(3)(Some(5))
    }

    "counts a file that can't be read as missing, for each of the map's files" in {
      val nonsense = Json.fromString("nonsense")
      List[Json => Option[Any]](Atlas.read, Floors.readIndex, GamePlaces.read).map(_(nonsense)) shouldBe List.fill(3)(None)
    }
  }

  "A place search" - {
    val lumbridge = Place("Lumbridge", 3222, 3218, 0, Place.Kind.Town)
    val rimmington = Place("Rimmington", 2957, 3214, 0, Place.Kind.Town)
    val (game, wiki) = (State.Loaded(Vector(lumbridge)), State.Loaded(Vector(rimmington)))
    val (unasked, loading) = (State.Missing(false, false), State.Missing(false, true))
    val (failed, retrying) = (State.Missing(true, false), State.Missing(true, true))

    def found(game: State[Vector[Place]], wiki: State[Vector[Place]]): Option[List[String]] =
      PlaceSearch.toMatcher(game, wiki).map(matcher => List("lumbridge", "rimmington").flatMap(matcher(_, 1)).map(_.name))

    "finds the places of whichever file has loaded" in Future.successful {
      found(game, wiki) shouldBe Some(List("Lumbridge", "Rimmington"))
      found(game, failed) shouldBe Some(List("Lumbridge"))
      found(failed, wiki) shouldBe Some(List("Rimmington"))
      found(failed, failed) shouldBe Some(List.empty)
    }

    "goes on finding them while the other file is asked for again" in Future.successful {
      found(game, retrying) shouldBe Some(List("Lumbridge"))
    }

    "waits for both files the first time" in Future.successful {
      List(found(game, loading), found(loading, failed), found(unasked, unasked)) shouldBe List.fill(3)(None)
    }

    "says why nothing matched" in Future.successful {
      PlaceSearch.whyNothing(game, wiki) shouldBe "No place by that name"
      PlaceSearch.whyNothing(game, failed) shouldBe "Some places couldn't be loaded"
      PlaceSearch.whyNothing(failed, wiki) shouldBe "Some places couldn't be loaded"
      PlaceSearch.whyNothing(failed, failed) shouldBe "The places couldn't be loaded"
      List((unasked, unasked), (game, loading), (game, retrying), (retrying, retrying)).map(PlaceSearch.whyNothing(_, _)) shouldBe
        List.fill(4)("Loading the places…")
    }
  }

  "The map" - {
    "can't be loaded only if both the game's maps and the world's tile index can't" in Future.successful {
      val failed = State.Missing(failed = true, loading = false)
      MapUnavailable.isUnavailable(failed, indexFailed = true, nothingLoaded = false) shouldBe true
      MapUnavailable.isUnavailable(failed, indexFailed = false, nothingLoaded = false) shouldBe false
      MapUnavailable.isUnavailable(State.Loaded(Atlas.empty), indexFailed = true, nothingLoaded = false) shouldBe false
      MapUnavailable.isUnavailable(State.Missing(failed = false, loading = true), indexFailed = true, nothingLoaded = false) shouldBe false
    }

    "can't be loaded either if a map's own tile index can't, and nor can any of its pictures" in Future.successful {
      MapUnavailable.isUnavailable(State.Loaded(Atlas.empty), indexFailed = true, nothingLoaded = true) shouldBe true
      MapUnavailable.isUnavailable(State.Loaded(Atlas.empty), indexFailed = false, nothingLoaded = true) shouldBe false
    }

    "goes on saying so while they're asked for again" in Future.successful {
      MapUnavailable.isUnavailable(State.Missing(failed = true, loading = true), indexFailed = true, nothingLoaded = false) shouldBe true
    }
  }
}
