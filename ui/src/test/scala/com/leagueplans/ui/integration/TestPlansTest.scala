package com.leagueplans.ui.integration

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.common.model.{Item, Shop}
import com.leagueplans.ui.model.plan.{Effect, Plan, Repetitions, Requirement, Step}
import com.leagueplans.ui.projection.calculation.{EffectResolver, StepErrorFinder}
import com.leagueplans.ui.projection.model.StepError
import com.leagueplans.ui.storage.ExportedPlanDecoder
import com.leagueplans.ui.storage.model.PlanExport
import com.leagueplans.ui.testutils.{readFile, readGameData}
import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.dom.AbortController
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.Assertion
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.compiletime.constValue
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.deriving.Mirror
import scala.scalajs.js
import scala.scalajs.js.Dynamic
import scala.scalajs.js.typedarray.{ArrayBuffer, Int8Array, byteArray2Int8Array}

/** The plans that previews of pull requests offer. Their files are as Settings downloads them, so to
  * change one, add it to a preview, edit it there, and download it. */
final class TestPlansTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val directory = "pr-previews/plans"
  private val fs = Dynamic.global.require("fs")
  private val zlib = Dynamic.global.require("zlib")

  private lazy val cache = readGameData()

  private val names: List[String] =
    fs.readdirSync(directory).asInstanceOf[js.Array[String]].toList.map(_.stripSuffix(".plan.gz"))

  private def read(name: String): Future[Plan] = {
    val content = zlib.gunzipSync(byteArray2Int8Array(readFile(s"$directory/$name.plan.gz").get))
    val bytes = new Int8Array(
      content.buffer.asInstanceOf[ArrayBuffer],
      content.byteOffset.asInstanceOf[Int],
      content.length.asInstanceOf[Int]
    ).toArray
    val result = Promise[Plan]()
    val owner = new ManualOwner
    ExportedPlanDecoder.decode(Decoder.decodeMessage(bytes)(using PlanExport.fileDecoder).toTry.get).foreach {
      case Right((_, plan)) => result.success(plan): Unit
      case Left(error) => result.failure(RuntimeException(s"Couldn't read $name: $error")): Unit
    }(using owner)
    result.future.andThen(_ => owner.killSubscriptions())
  }

  private def stepsOf(plan: Plan): List[Step] =
    plan.steps.toList.map(plan.steps.nodes)

  /** The positions of all of an enum's cases */
  private inline def casesOf[T](using mirror: Mirror.SumOf[T]): Set[Int] =
    (0 until constValue[Tuple.Size[mirror.MirroredElemLabels]]).toSet

  /** The problems that the app would show, by step */
  private def problems(plan: Plan): Future[Map[Step.ID, List[StepError]]] =
    new StepErrorFinder(plan.settings, plan.settings.initialPlayer, EffectResolver(plan.settings, cache), cache)
      .findAsync(plan.steps, new AbortController().signal)
      .map(_.get.errors.filter((_, errors) => errors.nonEmpty))

  private def hasNoProblems(name: String): Future[Assertion] =
    for {
      plan <- read(name)
      problems <- problems(plan)
    } yield problems.map((id, errors) => plan.steps.get(id).map(_.description) -> errors.map(_.message)) shouldBe Map.empty

  "TestPlans" - {
    "each plan is named after its file" - names.foreach(name =>
      name in read(name).map(_.name shouldBe name)
    )

    "only Problems has any problems" - names.filterNot(_ == "Problems").foreach(name =>
      name in hasNoProblems(name)
    )

    "Problems has them in the steps that say so" in {
      for {
        plan <- read("Problems")
        problems <- problems(plan)
      } yield {
        val steps = stepsOf(plan)
        steps.filter(step => problems.contains(step.id)).map(_.description) shouldBe
          steps.map(_.description).filter(_.startsWith("Problem: "))
      }
    }

    // No mode has both league tasks and grid tiles, so it takes two plans
    "Every effect and Grid Master have every kind of effect, repetition, and requirement" in {
      // Left out, as any purchase is a problem until the game data has shops
      val purchase = Effect.BuyFromShop(Shop.ID(1), Item.ID(1), quantity = 1, perRefresh = None, arrivalStock = None)
      Future.traverse(List("Every effect", "Grid Master"))(read).map { plans =>
        val steps = plans.flatMap(stepsOf)
        steps.flatMap(_.directEffects.underlying).map(_.ordinal).toSet shouldBe casesOf[Effect] - purchase.ordinal
        steps.map(_.repetitions.ordinal).toSet shouldBe casesOf[Repetitions]
        steps.flatMap(_.requirements).map(_.ordinal).toSet shouldBe casesOf[Requirement]
      }
    }
  }
}
