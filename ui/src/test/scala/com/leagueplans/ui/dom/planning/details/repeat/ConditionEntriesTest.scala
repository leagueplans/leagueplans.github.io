package com.leagueplans.ui.dom.planning.details.repeat

import com.leagueplans.common.model.Skill
import com.leagueplans.ui.dom.planning.details.repeat.ConditionEntries.Entry
import com.leagueplans.ui.model.plan.StopCondition.{Comparison, TimeOrigin}
import com.leagueplans.ui.model.plan.{Duration, ExpTarget, Step, StopCondition}
import com.leagueplans.ui.model.player.skill.Level
import com.leagueplans.ui.projection.calculation.loops.StopConditions.Leaf
import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.Var
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ListBuffer

final class ConditionEntriesTest extends AnyFreeSpec with Matchers {
  private val step = Step.ID.fromString("step")
  private val otherStep = Step.ID.fromString("other")
  private val level: Leaf = new StopCondition.SkillReaches(Skill.Hunter, ExpTarget.AtLevel(Level.L60), stopBefore = false)
  private val slots: Leaf = new StopCondition.FreeInventorySlots(Comparison.AtMost, 0, stopBefore = false)
  private val fewerSlots: Leaf = new StopCondition.FreeInventorySlots(Comparison.AtMost, 5, stopBefore = false)
  private val time: Leaf = new StopCondition.TimeElapsed(TimeOrigin.StepStart, Duration.seconds(60), stopBefore = false)

  /** A focused step, with what the plan has for each step, and every list of entries there's been */
  private final class Fixture(owner: ManualOwner, initial: Leaf*) {
    val focused: Var[Step.ID] = Var(step)
    val plan: Var[Map[Step.ID, List[Leaf]]] = Var(Map(step -> initial.toList))
    val entries: ConditionEntries = ConditionEntries()
    val seen: ListBuffer[List[Entry]] = ListBuffer.empty

    entries
      .of(focused.signal, focused.signal.combineWith(plan.signal).map((step, plan) => plan.getOrElse(step, List.empty)))
      .foreach(seen += _)(using owner)

    def now: List[Entry] = seen.last
    def conditions: List[(Leaf, Option[Int])] = now.map(entry => (entry.condition, entry.index))
    def idOf(condition: Leaf): Int = now.find(_.condition == condition).get.id

    def save(condition: Leaf, as: Leaf): Unit =
      entries.saveDraft(step, idOf(condition), as, plan.now().getOrElse(step, List.empty).size)(
        plan.update(plan => plan.updated(step, plan.getOrElse(step, List.empty) :+ as))
      )

    def remove(index: Int): Unit = {
      entries.removeSaved(step, index)
      plan.update(plan => plan.updated(step, plan(step).patch(index, Nil, 1)))
    }
  }

  private def withFixture(initial: Leaf*)(f: Fixture => Assertion): Assertion = {
    val owner = new ManualOwner
    try f(Fixture(owner, initial*))
    finally owner.killSubscriptions()
  }

  "ConditionEntries" - {
    "gives the plan's conditions, then new drafts, each with an ID of its own" in withFixture(level) { fixture =>
      fixture.entries.addDraft(step, slots)
      fixture.entries.addDraft(step, time)
      fixture.conditions shouldBe List((level, Some(0)), (slots, None), (time, None))
      fixture.now.map(_.id).distinct should have size 3
    }

    "changes and removes only the draft it's told to" in withFixture() { fixture =>
      fixture.entries.addDraft(step, slots)
      fixture.entries.addDraft(step, time)
      val id = fixture.idOf(slots)
      fixture.entries.changeDraft(step, id, fewerSlots)
      fixture.conditions shouldBe List((fewerSlots, None), (time, None))
      fixture.idOf(fewerSlots) shouldBe id
      fixture.entries.removeDraft(step, id)
      fixture.conditions shouldBe List((time, None))
    }

    "keeps a draft's ID as it's saved, and never leaves it out or gives it twice on the way" in withFixture(level) { fixture =>
      fixture.entries.addDraft(step, time)
      fixture.entries.addDraft(step, slots)
      val ids = fixture.now.map(_.id)
      val slotsID = fixture.idOf(slots)
      val seenBefore = fixture.seen.size

      fixture.save(slots, as = fewerSlots)
      fixture.conditions shouldBe List((level, Some(0)), (time, None), (fewerSlots, Some(1)))
      fixture.idOf(fewerSlots) shouldBe slotsID
      fixture.seen.size should be > seenBefore
      // In the same order too, as moving a row takes the focus from it
      all(fixture.seen.drop(seenBefore).map(_.map(_.id))) shouldBe ids
    }

    "says where each condition is in the plan, when drafts are saved in another order" in withFixture() { fixture =>
      fixture.entries.addDraft(step, slots)
      fixture.entries.addDraft(step, time)
      fixture.save(time, as = time)
      fixture.save(slots, as = slots)
      fixture.plan.now()(step) shouldBe List(time, slots)
      fixture.conditions shouldBe List((slots, Some(1)), (time, Some(0)))

      fixture.remove(0)
      fixture.conditions shouldBe List((slots, Some(0)))
    }

    "keeps the IDs of the conditions after one that's removed" in withFixture(level, slots, time) { fixture =>
      val (levelID, timeID) = (fixture.idOf(level), fixture.idOf(time))
      fixture.remove(1)
      fixture.now shouldBe List(Entry(step, levelID, level, Some(0)), Entry(step, timeID, time, Some(1)))
    }

    "keeps each step's conditions and drafts apart" in withFixture(level) { fixture =>
      fixture.entries.addDraft(step, slots)
      val before = fixture.now
      fixture.plan.update(_.updated(otherStep, List(level)))

      fixture.focused.set(otherStep)
      fixture.conditions shouldBe List((level, Some(0)))
      before.map(_.id) should not contain fixture.now.head.id

      fixture.focused.set(step)
      fixture.now shouldBe before
    }

    "drops the drafts when told to" in withFixture(level) { fixture =>
      fixture.entries.addDraft(step, slots)
      fixture.entries.clearDrafts()
      fixture.conditions shouldBe List((level, Some(0)))
    }
  }
}
