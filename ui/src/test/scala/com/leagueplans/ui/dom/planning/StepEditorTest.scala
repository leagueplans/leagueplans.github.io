package com.leagueplans.ui.dom.planning

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, Skill}
import com.leagueplans.ui.dom.planning.drag.DragSession.Dragged.{DraggedEffect, DraggedRequirement}
import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.forest.{Forest, ForestChange}
import com.leagueplans.ui.model.plan.Effect.AddItem
import com.leagueplans.ui.model.plan.{Effect, EffectList, ItemChange, Requirement, Step}
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.skill.{Level, Stats}
import com.leagueplans.ui.model.player.{Cache, FocusContext, GridStatus, Player}
import com.leagueplans.ui.projection.model.Projection
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.Var
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Using

final class StepEditorTest extends AnyFreeSpec with Matchers {
  private val player = Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Set.empty), GridStatus(Set.empty))

  private val logs =
    Item(
      Item.ID(1), gameID = None, "Logs", examine = "", NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
      Item.Bankable.Yes(stacks = true), stackable = false, noteable = true, equipmentType = None, InfoboxKey(1, List.empty)
    )
  private val cache = Cache(Set(logs), Set.empty, Set.empty, Set.empty, Set.empty)

  private val addLogs = AddItem(logs.id, ItemChange.By(3), Kind.Inventory, note = false)
  // After adding logs to an empty inventory, this comes to nothing, which only the player says
  private val dropLogs = AddItem(logs.id, ItemChange.Empty, Kind.Inventory, note = false)
  private val quest = Effect.CompleteQuest(1)
  private val level = Requirement.SkillLevel(Skill.Woodcutting, Level(30))
  private val higherLevel = Requirement.SkillLevel(Skill.Woodcutting, Level(40))

  private final class Page(steps: Step*)(using owner: ManualOwner) {
    val focus: Var[Option[Step.ID]] = Var(steps.headOption.map(_.id))
    val projection: Var[Projection] = Var(Projection(player, player, player, focus.now()))
    private var maybeLastChange: Option[ForestChange[Step.ID, Step]] = None
    val forester: Forester[Step.ID, Step] =
      Forester(
        Forest.from(steps.map(s => s.id -> s).toMap, steps.map(_.id -> List.empty).toMap, steps.map(_.id).toList),
        Observer.empty,
        onChange = change => maybeLastChange = Some(change)
      )
    val editor: StepEditor =
      StepEditor(forester, FocusContext(focus.signal, forester.signal, projection.signal), cache, Signal.fromValue(MainGame.settings))

    forester.signal.foreach(_ => ())
    editor.trackPlayerBefore
    private val effectObserver = editor.effectObserver.observe
    private val requirementObserver = editor.requirementObserver.observe

    def add(effects: Effect | Seq[Effect]): Unit = effectObserver.now().foreach(_.onNext(effects))
    def add(requirement: Requirement): Unit = requirementObserver.now().foreach(_.onNext(requirement))
    def undoLastChange(): Unit = maybeLastChange.foreach(forester.undo(_)(_ => ()))
    def canAdd: Boolean = effectObserver.now().nonEmpty || requirementObserver.now().nonEmpty
    def effects(step: Step): List[Effect] = forester.signal.now().get(step.id).toList.flatMap(_.directEffects.underlying)
    def requirements(step: Step): List[Requirement] = forester.signal.now().get(step.id).toList.flatMap(_.requirements)
  }

  private def step(name: String, effects: List[Effect] = List.empty, requirements: List[Requirement] = List.empty): Step =
    Step(name).deepCopy(directEffects = EffectList(effects), requirements = requirements)

  private def test(steps: Step*)(f: Page => Assertion): Assertion =
    Using(new ManualOwner)(owner => f(Page(steps*)(using owner)))(using _.killSubscriptions()).get

  "StepEditor" - {
    "adding to the focused step" - {
      val (first, second) = (step("First"), step("Second"))

      "puts effects at its end" in test(first, second) { page =>
        page.add(addLogs)
        page.add(quest)
        page.effects(first) shouldBe List(addLogs, quest)
        page.effects(second) shouldBe empty
      }

      "merges effects with the ones it has, dropping what comes to nothing there" in test(first) { page =>
        page.add(addLogs)
        page.add(dropLogs)
        page.effects(first) shouldBe empty
      }

      "keeps what might come to something, until the player before it has been worked out" in test(first, second) { page =>
        page.focus.set(Some(second.id))
        page.add(addLogs)
        page.add(dropLogs)
        page.effects(second) shouldBe List(dropLogs)
      }

      "keeps what might come to something at a step that isn't focused, whose player isn't known" in test(first, second) { page =>
        page.editor.addEffects(second.id, List(addLogs, dropLogs))
        page.effects(second) shouldBe List(dropLogs)
      }

      "can be undone in one go when several effects are added together" in test(first) { page =>
        page.add(List(addLogs, quest))
        page.effects(first) shouldBe List(addLogs, quest)
        page.undoLastChange()
        page.effects(first) shouldBe empty
      }

      "merges requirements with the ones it has" in test(first) { page =>
        page.add(level)
        page.add(higherLevel)
        page.requirements(first) shouldBe List(higherLevel)
      }

      "isn't offered without one" in test(first) { page =>
        page.focus.set(None)
        page.canAdd shouldBe false
      }
    }

    "merges what's left after an edit" in {
      val edited = step("Edited", List(addLogs, quest, dropLogs))
      test(edited) { page =>
        page.editor.editEffects(edited.id)(_.filterNot(_ == quest))
        page.effects(edited) shouldBe empty
      }
    }

    "moving a row to another step" - {
      "moves an effect, and can be undone in one go" in {
        val (source, target) = (step("Source", List(quest)), step("Target"))
        test(source, target) { page =>
          page.editor.moveContent(DraggedEffect(source.id, 0, quest), target.id)
          (page.effects(source), page.effects(target)) shouldBe (List.empty, List(quest))
          page.undoLastChange()
          (page.effects(source), page.effects(target)) shouldBe (List(quest), List.empty)
        }
      }

      "moves a requirement" in {
        val (source, target) = (step("Source", requirements = List(level)), step("Target"))
        test(source, target) { page =>
          page.editor.moveContent(DraggedRequirement(source.id, 0, level), target.id)
          (page.requirements(source), page.requirements(target)) shouldBe (List.empty, List(level))
        }
      }

      "does nothing if either step has gone, or it's dropped where it came from" in {
        val (source, target) = (step("Source", List(addLogs)), step("Target"))
        test(source, target) { page =>
          page.editor.moveContent(DraggedEffect(source.id, 0, addLogs), source.id)
          page.effects(source) shouldBe List(addLogs)
        }
        test(source, target) { page =>
          page.forester.remove(target.id)
          page.editor.moveContent(DraggedEffect(source.id, 0, addLogs), target.id)
          page.effects(source) shouldBe List(addLogs)
        }
        test(source, target) { page =>
          page.forester.remove(source.id)
          page.editor.moveContent(DraggedEffect(source.id, 0, addLogs), target.id)
          page.effects(target) shouldBe empty
        }
      }
    }
  }
}
