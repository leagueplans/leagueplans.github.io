package com.leagueplans.ui.dom.planning.player.item

import cats.data.NonEmptyList
import com.leagueplans.common.model.{EquipmentType, GridTile, InfoboxKey, Item, LeagueTask, Skill}
import com.leagueplans.ui.dom.planning.details.repeat.LoopSummary
import com.leagueplans.ui.dom.planning.details.{DurationText, RowAmounts, SubstepSummary}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.*
import com.leagueplans.ui.model.plan.Effect.*
import com.leagueplans.ui.model.plan.StopCondition.{Comparison, FreeInventorySlots, ItemCount, ItemForms, ItemLocation, SkillReaches, TimeElapsed, TimeOrigin}
import com.leagueplans.ui.model.player.diary.{DiaryRegion, DiaryTask, DiaryTier}
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.item.Depository.Kind.EquipmentSlot
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.shop.TestShops
import com.leagueplans.ui.model.player.skill.{Exp, Level, Stats}
import com.leagueplans.ui.model.player.{Cache, GridStatus, Player, Quest}
import com.leagueplans.ui.projection.calculation.loops.{LoopMessages, LoopTally}
import com.leagueplans.ui.projection.calculation.{EffectResolver, StepErrorFinder}
import com.leagueplans.ui.projection.model.{LoopRun, StepLoop}
import org.scalajs.dom.AbortController
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.Assertion
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.compiletime.constValueTuple
import scala.concurrent.{ExecutionContext, Future}
import scala.deriving.Mirror

/** A number that takes a second to type can ask for unlimited work. A list as long as a number in the
  * plan, such as a row for each of 200 million shrimps, froze the site for good. So with every number
  * at its largest, whatever's shown has to come to a list, and to text, of limited length.
  *
  * A new kind of effect, requirement, or condition needs an example here, or the test of which kinds
  * are covered fails.
  *
  * How long a loop's passes take to list isn't covered.
  */
final class LargestNumbersTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val most = Int.MaxValue
  private val least = Int.MinValue
  // Exp is stored in tenths, so the most a plan can hold isn't a whole number
  private val mostExp = Exp.tenths(most)

  private def item(id: Int, stackable: Boolean, bankable: Item.Bankable, equipmentType: Option[EquipmentType]): Item =
    Item(
      Item.ID(id),
      gameID = None,
      name = s"Item $id",
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path(s"$id/1.png"))),
      bankable,
      stackable,
      noteable = !stackable,
      equipmentType,
      infobox = InfoboxKey(id, List.empty)
    )

  /** Between them, they take a slot each and share one, in every place */
  private val shrimp = item(1, stackable = false, Item.Bankable.Yes(stacks = true), equipmentType = None)
  private val clue = item(2, stackable = false, Item.Bankable.Yes(stacks = false), equipmentType = None)
  private val arrow = item(3, stackable = true, Item.Bankable.Yes(stacks = true), Some(EquipmentType.Ammo))
  private val sword = item(4, stackable = false, Item.Bankable.No, Some(EquipmentType.Weapon))
  private val items = List(shrimp, clue, arrow, sword)
  private val places: List[Kind] = Kind.Inventory :: Kind.Bank :: EquipmentSlot.values.toList

  private val cache = Cache(
    items.toSet ++ TestShops.items,
    Set(Quest(1, "Quest", points = 1)),
    Set(DiaryTask(1, DiaryRegion.Ardougne, DiaryTier.Easy, "Task")),
    Set(LeagueTask(1, "Task", "Do a task")),
    Set(GridTile(1, "Tile", row = 0, column = 0))
  ).copy(shops = TestShops.shops)
  private val settings = Plan.Settings.Deferred(MainGame)
  private val resolver = EffectResolver(settings, cache)
  private val start =
    Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Skill.values.toSet), GridStatus(Set.empty))

  private val targets = List(ExpTarget.AtLevel(Level(99)), ExpTarget.AtExp(mostExp))

  private val effects: List[Effect] =
    (for {
      item <- items
      place <- places
      change <- List(ItemChange.By(most), ItemChange.By(least), ItemChange.Fill, ItemChange.Empty)
      noted <- List(false, true)
    } yield AddItem(item.id, change, place, noted)) ++
      (for {
        item <- items
        source <- places
        target <- places
        quantity <- List(ItemQuantity.Exact(most), ItemQuantity.Max)
      } yield MoveItem(item.id, quantity, source, notedInSource = false, target, noteInTarget = false)) ++
      (for {
        item <- TestShops.items
        perRefresh <- List(None, Some(1), Some(most))
        arrivalStock <- List(None, Some(0), Some(most))
      } yield BuyFromShop(TestShops.shop.id, item.id, most, perRefresh, arrivalStock)) ++
      targets.map(GainExpToTarget(Skill.Fishing, _, expEach = Some(Exp.tenths(1)))) ++
      DepositSource.values.map(DepositAll(_)) ++
      List(
        GainExp(Skill.Fishing, most, mostExp),
        GainExp(Skill.Fishing, least, mostExp),
        UnlockSkill(Skill.Fishing),
        CompleteQuest(1),
        CompleteDiaryTask(1),
        CompleteLeagueTask(1),
        CompleteGridTile(1),
        SetBankPin,
        BuyBankSpace(most),
        BuyBankSpace(1)
      )

  private val requirements: List[Requirement] = {
    val level = Requirement.SkillLevel(Skill.Fishing, Level(99))
    val holds = Requirement.Holds(shrimp.id, Requirement.Where.InventoryOrEquipped)
    List(level, holds, Requirement.And(level, holds), Requirement.Or(level, holds))
  }

  private val conditions: List[StopCondition] = {
    val leaves =
      targets.map(SkillReaches(Skill.Fishing, _, stopBefore = true)) ++
        List(
          ItemCount(shrimp.id, ItemLocation.Bank, ItemForms.Unnoted, Comparison.AtLeast, most, stopBefore = true),
          FreeInventorySlots(Comparison.AtMost, most, stopBefore = true),
          TimeElapsed(TimeOrigin.PlanStart, Duration.seconds(most), stopBefore = true),
          TimeElapsed(TimeOrigin.StepStart, Duration.ticks(most), stopBefore = true)
        )
    leaves ++ List(leaves.reduce(StopCondition.And(_, _)), leaves.reduce(StopCondition.Or(_, _)))
  }

  private inline def kinds[T](using mirror: Mirror.SumOf[T]): Set[String] =
    constValueTuple[mirror.MirroredElemLabels].toList.map(_.toString).toSet

  private def kindsOf(values: Iterable[Any]): Set[String] =
    values.map {
      case product: Product => product.productPrefix
      case other => other.toString
    }.toSet

  /** Everything held in every place, after as many as there can be were added more than once */
  private val fullest: Player = {
    val adding = for {
      place <- places
      item <- items
      noted <- List(false, true)
    } yield AddItem(item.id, ItemChange.By(most), place, noted)
    resolver.resolve(start, (adding ++ adding :+ GainExp(Skill.Fishing, most, mostExp))*)
  }

  /** No longer than what a person could have typed out, so not as long as any number in the plan */
  private def limited(rows: Iterable[?], atMost: Int = 100): Assertion =
    rows.size should be <= atMost

  private def limited(text: String): Assertion =
    withClue(text.take(200))(text.length should be <= 500)

  /** The problems of a plan with only this step, which starts from this player */
  private def problemsOf(step: Step, player: Player): Future[List[String]] =
    new StepErrorFinder(settings, player, resolver, cache)
      .findAsync(Forest.from(Map(step.id -> step), Map.empty, List(step.id)), new AbortController().signal)
      .map(_.get.errors.getOrElse(step.id, List.empty).map(_.message))

  /** What the sections and the step details list about a player, and about the change from another */
  private def checkShown(before: Player, after: Player): Assertion = {
    places.foreach { place =>
      val held = after.get(place)
      val runs = cache.stackRuns(held)
      limited(runs)
      // As the bank and inventory show them, whose spaces are the most there can be
      limited(DepositoryStacks.listWithin(runs, after.capacity(place)), after.capacity(place))
      limited(DepositoryStacks.listBeyond(runs, after.capacity(place), renderLimit = 80), atMost = 80)
      limited(cache.itemise(held, limit = 28), atMost = 28)
      cache.slotsFilled(held) should be >= 0
    }
    limited(SubstepSummary.between(before, after, cache.items(_).fullName, _ => false))
  }

  "With every number in a plan at its largest" - {
    "every kind of effect, requirement, and condition is covered" in {
      kindsOf(effects) shouldEqual kinds[Effect]
      kindsOf(effects.collect { case add: AddItem => add.change }) shouldEqual kinds[ItemChange]
      kindsOf(effects.collect { case move: MoveItem => move.quantity }) shouldEqual kinds[ItemQuantity]
      kindsOf(targets) shouldEqual kinds[ExpTarget]
      kindsOf(requirements) shouldEqual kinds[Requirement]
      kindsOf(conditions) shouldEqual kinds[StopCondition]
      kinds[Repetitions] shouldEqual Set("Fixed", "Until")
    }

    "each effect leaves a player that can be shown" in {
      effects.foreach { effect =>
        List(start, fullest).foreach { player =>
          val once = resolver.resolve(player, effect)
          withClue(effect)(checkShown(player, resolver.resolve(once, effect)))
        }
      }
      succeed
    }

    "each effect and requirement has a row and problems of limited length" in {
      effects.foreach { effect =>
        RowAmounts.of(effect, cache.items).foreach(amount => limited(amount.toString))
      }
      val steps =
        effects.map(effect => Step("effect").deepCopy(directEffects = EffectList(List(effect)))) ++
          requirements.map(requirement => Step("requirement").deepCopy(requirements = List(requirement)))
      val checks = for {
        step <- steps
        player <- List(start, fullest)
      } yield problemsOf(step, player).map { problems =>
        limited(problems)
        problems.foreach(limited(_))
      }
      Future.sequence(checks).map(_ => succeed)
    }

    "each repeat condition is described at limited length" in {
      conditions.foreach { condition =>
        val until = Repetitions.Until(condition, max = Some(most))
        val outcomes = List(
          LoopRun.Outcome.AlreadyMet(List(condition)),
          LoopRun.Outcome.Met(List(condition)),
          LoopRun.Outcome.StoppedBefore(List(condition)),
          LoopRun.Outcome.NoProgress,
          LoopRun.Outcome.TooSlow(Long.MaxValue),
          LoopRun.Outcome.ReachedMax(most),
          LoopRun.Outcome.ReachedCap(most)
        )
        outcomes.foreach { outcome =>
          val run = LoopRun(most, outcome, List(LoopRun.Passed(most, List(condition))))
          // Alone, and inside a step that repeats
          List(List.empty, List(((), most))).foreach { path =>
            val tally = LoopTally.empty[Unit].add(run, path)
            val passes = LoopMessages.summarise(tally, condition, "Step", _ => Some("Outer step"), cache)
            limited(LoopSummary.count(passes))
            limited(LoopSummary.tooltip(condition, Some(passes), cache.items))
            LoopSummary.result(StepLoop(until, passes), cache.items) match {
              case LoopSummary.Result.Stops(text) => limited(text)
              case LoopSummary.Result.Problems(problems, _) =>
                limited(problems)
                problems.foreach { problem =>
                  limited(problem.message)
                  limited(problem.where)
                  problem.where.foreach(limited(_))
                }
            }
          }
        }
      }
      succeed
    }

    "times are written at limited length" in {
      List(Duration.ticks(most), Duration.seconds(most), Duration.ticks(least)).foreach { duration =>
        limited(DurationText.format(duration))
        limited(DurationText.formatElapsed(duration.asScala))
      }
      limited(DurationText.formatElapsed(scala.concurrent.duration.Duration.Inf))
    }

    "nested steps have problems of limited length, for the most repetitions that can be typed" in {
      val inner = Step("inner").deepCopy(
        directEffects = EffectList(effects),
        requirements = requirements,
        duration = Duration.seconds(most)
      )
      // Few enough in all to play quickly. The rows are the same however many there are.
      val outer = Step("outer").deepCopy(repetitions = Repetitions.Fixed(3))
      val outermost = Step("outermost").deepCopy(repetitions = Repetitions.Fixed(3))
      val forest = Forest.from(
        List(outermost, outer, inner).map(step => step.id -> step).toMap,
        Map(outermost.id -> List(outer.id), outer.id -> List(inner.id)),
        List(outermost.id)
      )

      new StepErrorFinder(settings, start, resolver, cache)
        .findAsync(forest, new AbortController().signal)
        .map { found =>
          val errors = found.get.errors(inner.id)
          limited(errors, atMost = 3 * (effects.size + requirements.size))
          errors.foreach(error => limited(error.message))
          limited(DurationText.formatElapsed(found.get.endTime))
        }
    }
  }
}
