package com.leagueplans.ui.projection.calculation

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, Skill}
import com.leagueplans.ui.model.common.forest.{Forest, ForestInterpreter, ForestPropertyTest, ForestResolver}
import com.leagueplans.ui.model.plan.*
import com.leagueplans.ui.model.plan.StopCondition.{Comparison, ItemForms, ItemLocation, TimeOrigin}
import com.leagueplans.ui.model.player.item.Depository
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.skill.{Exp, Level, Stats}
import com.leagueplans.ui.model.player.{Cache, GridStatus, Player}
import com.leagueplans.ui.projection.calculation.StepErrorFinder.Findings
import com.leagueplans.ui.model.player.shop.Purchases
import org.scalacheck.Gen
import org.scalacheck.rng.Seed
import org.scalajs.dom.AbortController
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.Assertion
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}

/** Folding a forest again from a checkpoint has to come to exactly what folding all of it does */
final class CheckpointsTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val feathers =
    Item(
      Item.ID(314),
      gameID = None,
      "Feather",
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
      Item.Bankable.Yes(stacks = true),
      stackable = true,
      noteable = false,
      equipmentType = None,
      infobox = InfoboxKey(1, List.empty)
    )
  private val cache = Cache(Set(feathers), Set.empty, Set.empty, Set.empty, Set.empty)
  private val resolver = EffectResolver(List.empty, _ => 0, cache, Purchases.none)
  private val player = Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Skill.values.toSet), GridStatus(Set.empty))

  private def newFinder(): StepErrorFinder =
    new StepErrorFinder(Plan.Settings.Deferred(MainGame), player, resolver, cache)

  private def find(finder: StepErrorFinder, forest: Forest[Step.ID, Step]): Future[Findings] =
    finder.findAsync(forest, new AbortController().signal).map(_.get)

  private def inTurn[A](values: List[A])(f: A => Future[Assertion]): Future[Assertion] =
    values.foldLeft(Future.successful(succeed))((previous, value) => previous.flatMap(_ => f(value)))

  private def feathersBy(n: Int): Effect =
    Effect.AddItem(feathers.id, ItemChange.By(n), Depository.Kind.Inventory, note = false)

  private val effectGen: Gen[Effect] =
    Gen.oneOf(
      Effect.GainExp(Skill.Fishing, 1, Exp(50)),
      Effect.GainExpToTarget(Skill.Fishing, ExpTarget.AtLevel(Level(3)), expEach = None),
      // Taking more than are held is a problem
      feathersBy(5),
      feathersBy(-3)
    )

  private val conditionGen: Gen[StopCondition] =
    for {
      stopBefore <- Gen.oneOf(true, false)
      condition <- Gen.oneOf(
        StopCondition.SkillReaches(Skill.Fishing, ExpTarget.AtLevel(Level(4)), stopBefore),
        StopCondition.ItemCount(feathers.id, ItemLocation.Inventory, ItemForms.Unnoted, Comparison.AtMost, 2, stopBefore),
        StopCondition.TimeElapsed(TimeOrigin.StepStart, Duration.ticks(12), stopBefore),
        StopCondition.TimeElapsed(TimeOrigin.PlanStart, Duration.ticks(40), stopBefore)
      )
    } yield condition

  // Mostly steps that play once, since checkpoints are only taken outside of steps that repeat
  private val repetitionsGen: Gen[Repetitions] =
    Gen.frequency(
      8 -> Gen.const(Repetitions.once),
      1 -> Gen.oneOf(0, 2, 3).map(Repetitions.Fixed(_)),
      1 -> Gen.zip(conditionGen, Gen.option(Gen.choose(0, 6))).map(Repetitions.Until(_, _))
    )

  private def detailsGen(timed: Boolean): Gen[StepDetails] =
    for {
      name <- Gen.oneOf("Fish", "Cook", "Bank")
      effects <- Gen.choose(0, 2).flatMap(Gen.listOfN(_, effectGen))
      requirements <- Gen.frequency(5 -> Gen.const(List.empty), 1 -> Gen.const(List(Requirement.SkillLevel(Skill.Fishing, Level(3)))))
      repetitions <- repetitionsGen
      ticks <- if (timed) Gen.oneOf(0, 0, 5) else Gen.const(0)
    } yield StepDetails(name).copy(
      directEffects = EffectList(effects),
      requirements = requirements,
      repetitions = repetitions,
      duration = Duration.ticks(ticks)
    )

  private type Edit = Forest[Step.ID, Step] => Forest[Step.ID, Step]

  /** Edits to the steps of a plan by their position in it, so that they always find one */
  private val editGen: Gen[Edit] = {
    def edit(f: (ForestInterpreter[Step.ID, Step], Vector[Step.ID]) => List[Forest.Update[Step.ID, Step]]): Edit =
      forest => ForestResolver.resolve(forest, f(ForestInterpreter(forest), forest.toList.toVector))

    def at(ids: Vector[Step.ID], position: Int): Step.ID =
      ids(position % ids.size)

    for {
      position <- Gen.choose(0, 1000)
      other <- Gen.option(Gen.choose(0, 1000))
      id <- Gen.choose(0, Int.MaxValue).map(n => Step.ID.fromString(s"new-$n"))
      details <- detailsGen(timed = true)
      result <- Gen.frequency(
        3 -> edit((interpreter, ids) => interpreter.update(at(ids, position), _.copy(details = details))),
        1 -> edit((interpreter, ids) => interpreter.update(at(ids, position), _.deepCopy(description = "Renamed"))),
        1 -> edit((interpreter, ids) => interpreter.update(at(ids, position), _.deepCopy(duration = Duration.ticks(7)))),
        2 -> edit((interpreter, ids) => interpreter.addOption(Step(id, details), other.map(at(ids, _)))),
        2 -> edit((interpreter, ids) => interpreter.move(at(ids, position), other.map(at(ids, _)))),
        1 -> edit((interpreter, ids) => if (ids.size > 5) interpreter.remove(at(ids, position)) else List.empty)
      )
    } yield result
  }

  /** Plans big enough for several checkpoints, some with no step that takes any time */
  private val planGen: Gen[Forest[Step.ID, Step]] =
    for {
      size <- Gen.choose(100, 300)
      timed <- Gen.oneOf(true, false)
      // Each step goes inside one of the few before it, or at the top level
      parents <- Gen.listOfN(size, Gen.option(Gen.choose(1, 4)))
      details <- Gen.listOfN(size, detailsGen(timed))
    } yield {
      def id(i: Int) = Step.ID.fromString(s"step-$i")
      details.zip(parents).zipWithIndex.foldLeft(Forest.empty[Step.ID, Step]) { case (forest, ((details, parent), i)) =>
        val updates = ForestInterpreter(forest).addOption(Step(id(i), details), parent.map(i - _).filter(_ >= 0).map(id))
        ForestResolver.resolve(forest, updates)
      }
    }

  private def sample[A](count: Int, seed: Long)(gen: Gen[A]): List[A] =
    Gen.listOfN(count, gen).pureApply(Gen.Parameters.default, Seed(seed))

  "Checkpoints" - {
    "give the same findings after each edit as starting again" in {
      inTurn(sample(25, seed = 22122026)(Gen.zip(planGen, Gen.listOfN(12, editGen)))) { (plan, edits) =>
        val reused = newFinder()
        val versions = edits.scanLeft(plan)((forest, edit) => edit(forest))
        inTurn(versions)(forest =>
          for {
            resumed <- find(reused, forest)
            fresh <- find(newFinder(), forest)
          } yield withClue(s"$forest:")(resumed shouldBe fresh)
        )
      }
    }

    "give the same findings for small plans changed in every way" in {
      inTurn(sample(100, seed = 24122026)(ForestPropertyTest.opsGen)) { ops =>
        val reused = newFinder()
        val versions = ops.scanLeft(Forest.empty[Step.ID, Step])((forest, op) => ForestPropertyTest.resolveAll(forest, List(op)))
        inTurn(versions)(forest =>
          for {
            resumed <- find(reused, forest)
            fresh <- find(newFinder(), forest)
          } yield withClue(s"$forest:")(resumed shouldBe fresh)
        )
      }
    }

    "give the same findings after searches that were aborted" in {
      inTurn(sample(25, seed = 23122026)(Gen.zip(planGen, Gen.listOfN(6, editGen)))) { (plan, edits) =>
        val reused = newFinder()
        val versions = edits.scanLeft(plan)((forest, edit) => edit(forest))
        versions.init.foreach { forest =>
          // Plays the first few hundred repetitions before it can be aborted
          val controller = new AbortController()
          reused.findAsync(forest, controller.signal): Unit
          controller.abort()
        }
        for {
          resumed <- find(reused, versions.last)
          fresh <- find(newFinder(), versions.last)
        } yield resumed shouldBe fresh
      }
    }

    // Saved plans can have these, as only faults that would hang the app are rejected
    "ignore a top-level step that's missing" in {
      val steps = (1 to 200).toList.map(i => Step(Step.ID.fromString(s"step-$i"), StepDetails("").copy(directEffects = EffectList(List(feathersBy(1))))))
      val roots = steps.map(_.id).patch(100, List(Step.ID.fromString("missing")), 0)
      val forest = Forest.from(steps.map(s => s.id -> s).toMap, Map.empty, roots)
      val edited = forest.map((id, step) => if (id == steps.last.id) step.deepCopy(directEffects = EffectList(List(feathersBy(-300)))) else step)
      val reused = newFinder()
      for {
        _ <- find(reused, forest)
        resumed <- find(reused, edited)
        fresh <- find(newFinder(), edited)
      } yield {
        resumed.errors.keySet shouldBe Set(steps.last.id)
        resumed shouldBe fresh
      }
    }

    "report a step that can't be checked as a failure, wherever it's resumed from" in {
      val unknownItem = Requirement.Holds(Item.ID(-1), Requirement.Where.Inventory)
      val steps = (1 to 1200).toList.map(i => Step(Step.ID.fromString(s"step-$i"), StepDetails("")))
      val broken = steps.last.deepCopy(requirements = List(unknownItem))
      val forest = Forest.from((steps.init :+ broken).map(s => s.id -> s).toMap, Map.empty, steps.map(_.id))
      val edited = forest.map((id, step) => if (id == broken.id) step.deepCopy(duration = Duration.ticks(1)) else step)
      val reused = newFinder()
      for {
        _ <- recoverToSucceededIf[NoSuchElementException](find(reused, forest))
        // Close enough to the last checkpoint to be played before the worker first pauses
        result <- recoverToSucceededIf[NoSuchElementException](find(reused, edited))
      } yield result
    }

    "leave out" - {
      val looping = new ForestFolder.Looping[Int, List[Int]] {
        def repetitions(value: Int): Repetitions = Repetitions.once
        def duration(value: Int): Option[scala.concurrent.duration.Duration] = None
        def context(acc: List[Int], shortfalls: loops.Shortfalls): loops.LoopContext = throw IllegalStateException("No conditions")
        def shortfalls(acc: List[Int], value: Int, reps: Int): loops.Shortfalls = loops.Shortfalls.none
      }

      def flat(values: Seq[Int]): Forest[Int, Int] =
        Forest.from(values.map(n => n -> n).toMap, Map.empty, values.toList)

      /** The steps played while folding each forest in turn, sharing checkpoints */
      def played(checkpoints: ForestFolder.Checkpoints[Int, Int, List[Int]], forests: Forest[Int, Int]*): Future[List[List[Int]]] =
        forests.foldLeft(Future.successful(List.empty[List[Int]])) { (previous, forest) =>
          previous.flatMap { earlier =>
            val steps = List.newBuilder[Int]
            ForestFolder.foldLeftAsync(forest, List.empty[Int], new AbortController().signal, looping, checkpoints = Some(checkpoints)) {
              (acc, value, _) => steps += value; value :: acc
            }.map { result =>
              result.get.acc.reverse shouldBe forest.toList
              earlier :+ steps.result()
            }
          }
        }

      "everything when nothing has changed" in {
        val forest = flat(1 to 500)
        played(ForestFolder.Checkpoints(_ == _), forest, forest).map(_.last shouldBe List.empty)
      }

      "what's well before a change" in {
        played(ForestFolder.Checkpoints(_ == _), flat(1 to 1000), flat((1 to 900) ++ (902 to 1000))).map { runs =>
          runs.last.size should be < 200
          runs.last should contain allElementsOf (902 to 1000)
        }
      }

      "everything before a step added at the end, however many are" in {
        val checkpoints = ForestFolder.Checkpoints[Int, Int, List[Int]](_ == _)
        played(checkpoints, (500 to 900).map(n => flat(1 to n))*).map { runs =>
          runs.tail.map(_.size).distinct shouldBe List(1)
          // Checkpoints are still kept along the way, not only at the end
          checkpoints.size should be > 10
        }
      }
    }

    // The worker pauses after every 500 repetitions, and starting from a checkpoint moves the pauses
    "word a repeated step's problems the same wherever the worker pauses" in {
      val repeated = Step(Step.ID.fromString("repeated"), StepDetails("Sell").copy(directEffects = EffectList(List(feathersBy(-3))), repetitions = Repetitions.Fixed(3)))
      inTurn((495 to 501).toList) { count =>
        val steps = (1 to count).toList.map(i => Step(Step.ID.fromString(s"step-$i"), StepDetails(""))) :+ repeated
        find(newFinder(), Forest.from(steps.map(s => s.id -> s).toMap, Map.empty, steps.map(_.id))).map(findings =>
          withClue(s"after $count steps:")(findings.errors(repeated.id).map(_.message) shouldBe List("1st time: The inventory has no Feather at this step, short of 3"))
        )
      }
    }

    "are limited in number, and spread over the whole plan" in {
      val checkpoints = ForestFolder.Checkpoints[Step, Step.ID, Unit](_ == _)
      val steps = (0 until 20000).toList.map(i => Step(Step.ID.fromString(s"step-$i"), StepDetails("")))
      val forest = Forest.from(steps.map(s => s.id -> s).toMap, Map.empty, steps.map(_.id))
      val looping = StepLooping[Unit](resolver, cache, _ => player)
      ForestFolder.foldLeftAsync(forest, (), new AbortController().signal, looping, checkpoints = Some(checkpoints))((_, _, _) => ()).map { _ =>
        checkpoints.size should (be <= ForestFolder.Checkpoints.limit and be >= ForestFolder.Checkpoints.limit / 2)
      }
    }
  }
}
