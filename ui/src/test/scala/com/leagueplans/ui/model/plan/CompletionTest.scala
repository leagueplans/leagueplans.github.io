package com.leagueplans.ui.model.plan

import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.common.forest.ForestResolver
import com.leagueplans.ui.model.plan.StopCondition.Comparison
import org.scalacheck.Gen
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckDrivenPropertyChecks

import scala.language.implicitConversions

final class CompletionTest extends AnyFreeSpec with Matchers with ScalaCheckDrivenPropertyChecks {
  override implicit val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 500)

  private final case class Tree(id: String, repetitions: Repetitions, substeps: List[Tree])

  private val full = Repetitions.Until(StopCondition.FreeInventorySlots(Comparison.AtMost, 0, stopBefore = false), max = None)
  private def step(id: String)(substeps: Tree*): Tree = Tree(id, Repetitions.once, substeps.toList)
  private def loop(id: String, repetitions: Repetitions = Repetitions.Fixed(3))(substeps: Tree*): Tree =
    Tree(id, repetitions, substeps.toList)

  private given Conversion[String, Step.ID] = Step.ID.fromString(_)
  private def ids(ids: String*): Set[Step.ID] = ids.map(Step.ID.fromString).toSet

  private def plan(trees: Tree*): Forest[Step.ID, Step] = {
    def all(tree: Tree): List[Tree] = tree +: tree.substeps.flatMap(all)
    val steps = trees.toList.flatMap(all)
    Forest.from(
      steps.map(t => Step.ID.fromString(t.id) -> Step(t.id, StepDetails(t.id).copy(repetitions = t.repetitions))).toMap,
      steps.map(t => Step.ID.fromString(t.id) -> t.substeps.map(s => Step.ID.fromString(s.id))).toMap,
      trees.toList.map(t => Step.ID.fromString(t.id))
    )
  }

  /** Two groups, one inside the other, a loop with another inside it, and a step on its own */
  private val example = plan(
    step("group")(step("a")(), step("inner")(step("b")(), step("c")())),
    loop("loop")(step("d")(), loop("nested")(step("e")())),
    step("f")()
  )

  private def ticked(steps: String*): Completion = Completion(ids(steps*), last = None)

  "Completion" - {
    "the steps that can be ticked" - {
      def tickable(forest: Forest[Step.ID, Step]): Set[Step.ID] =
        forest.nodes.keySet.filter(Completion.isTickable(_, forest))

      "are those without substeps, and the outermost repeated ones" in {
        tickable(example) shouldEqual ids("a", "b", "c", "loop", "f")
      }

      "include steps that repeat until a condition is met, and repeated steps without substeps" in {
        tickable(plan(loop("until", full)(step("x")()), loop("leaf")(), loop("leaf until", full)())) shouldEqual
          ids("until", "leaf", "leaf until")
      }

      "include repeated steps inside groups" in {
        tickable(plan(step("group")(loop("loop")(step("x")())))) shouldEqual ids("loop")
      }

      "are none for an empty plan, or a step that isn't in the plan" in {
        tickable(Forest.empty) shouldEqual Set.empty
        Completion.isTickable("gone", example) shouldBe false
      }
    }

    "a step is done" - {
      "without substeps, when it's ticked" in {
        ticked("f").done(example) shouldEqual ids("f")
      }

      "with substeps, when everything inside it that can be ticked is" in {
        ticked("b", "c").done(example) shouldEqual ids("b", "c", "inner")
        ticked("a", "b").done(example) shouldEqual ids("a", "b")
        ticked("a", "b", "c").done(example) shouldEqual ids("a", "b", "c", "inner", "group")
      }

      "inside a repeated step, when the outermost one is" in {
        ticked("loop").done(example) shouldEqual ids("loop", "d", "nested", "e")
      }

      "never because of a tick on a step that can't be ticked, or isn't in the plan" in {
        ticked("group", "inner", "d", "nested", "e", "gone").done(example) shouldEqual Set.empty
        ticked("gone").isDone("gone", example) shouldBe false
      }

      "as worked out one at a time, in any plan" in forAll(genPlan, genTicks) { (forest, ticks) =>
        val completion = Completion(ticks, last = None)
        val done = completion.done(forest)
        done shouldEqual forest.nodes.keySet.filter(completion.isDone(_, forest))
        done shouldEqual forest.nodes.keySet.filter(simplyDone(_, forest, ticks))
      }
    }

    "changing the plan" - {
      def change(forest: Forest[Step.ID, Step])(updates: Update[Step.ID, Step]*): Forest[Step.ID, Step] =
        ForestResolver.resolve(forest, updates.toList)
      val all = ticked("a", "b", "c", "loop", "f")

      "moving a step that isn't done into a finished group makes it not done, and moving it out makes it done" in {
        val completion = ticked("a", "b", "c")
        val moved = change(example)(Update.AddLink("f", "inner"))
        completion.done(moved) shouldEqual ids("a", "b", "c")
        completion.done(change(moved)(Update.RemoveLink("f", "inner"))) should contain allOf ("inner": Step.ID, "group": Step.ID)
      }

      "adding a substep to a repeated step that's done leaves it done" in {
        val added = Step("new", StepDetails("new"))
        all.done(change(example)(Update.AddNode(added.id, added), Update.AddLink(added.id, "loop"))) should contain allOf ("loop": Step.ID, "new": Step.ID)
      }

      "a step that gains substeps goes by them, and by its own tick again once it loses them" in {
        val nested = change(example)(Update.AddLink("f", "a"))
        ticked("a").done(nested) shouldEqual Set.empty
        ticked("a").done(change(nested)(Update.RemoveLink("f", "a"))) shouldEqual ids("a")
      }

      "a repeated step that stops repeating goes by its substeps" in {
        val once = change(example)(Update.UpdateData("loop", example.nodes("loop").deepCopy(repetitions = Repetitions.once)))
        ticked("loop").done(once) shouldEqual Set.empty
        ticked("d", "nested").done(once) shouldEqual ids("d", "nested", "e", "loop")
      }

      "bringing back a deleted step brings back its tick" in {
        val deleted = change(example)(Update.RemoveNode("f"))
        all.done(deleted) should not contain ("f": Step.ID)
        all.done(change(deleted)(Update.AddNode("f", example.nodes("f")))) should contain("f": Step.ID)
      }
    }

    "ticking" - {
      "a step ticks it, and remembers it as the last" in {
        Completion.none.tick("f", example) shouldEqual Completion(ids("f"), Some("f"))
        Completion.none.tick("loop", example) shouldEqual Completion(ids("loop"), Some("loop"))
      }

      "a group ticks everything inside it that can be, and remembers the group" in {
        Completion.none.tick("group", example) shouldEqual Completion(ids("a", "b", "c"), Some("group"))
      }

      "a step that's inside a repeated one, or isn't in the plan, does nothing" in {
        val completion = Completion(ids("a"), Some("a"))
        List("d", "nested", "e", "gone").foreach(completion.tick(_, example) shouldEqual completion)
      }
    }

    "unticking" - {
      val all = Completion(ids("a", "b", "c", "loop", "f"), Some("f"))

      "a step clears it, and nothing after it" in {
        all.untick("a", example) shouldEqual Completion(ids("b", "c", "loop", "f"), Some("f"))
      }

      "a group clears everything inside it" in {
        all.untick("group", example) shouldEqual Completion(ids("loop", "f"), Some("f"))
      }

      "forgets the last step ticked only if it's among those cleared" in {
        all.untick("f", example).last shouldEqual None
        all.copy(last = Some("b")).untick("group", example).last shouldEqual None
        all.copy(last = Some("group")).untick("group", example).last shouldEqual None
        all.copy(last = Some("group")).untick("b", example).last shouldEqual Some("group": Step.ID)
      }

      "a step that's inside a repeated one, or isn't in the plan, does nothing" in {
        List("d", "nested", "e", "gone").foreach(all.untick(_, example) shouldEqual all)
      }
    }

    "ticking everything up to a step" - {
      "ticks what's before it in the plan, and the step" in {
        Completion.none.tickUpTo("b", example) shouldEqual Completion(ids("a", "b"), Some("b"))
        Completion.none.tickUpTo("f", example) shouldEqual Completion(ids("a", "b", "c", "loop", "f"), Some("f"))
      }

      "ticks everything in the step" in {
        Completion.none.tickUpTo("inner", example) shouldEqual Completion(ids("a", "b", "c"), Some("inner"))
      }

      "ticks the repeated step that the step is in, as that's before it" in {
        Completion.none.tickUpTo("d", example) shouldEqual Completion(ids("a", "b", "c", "loop"), Some("d"))
      }

      "keeps what's already ticked after it" in {
        ticked("f").tickUpTo("a", example).ticked shouldEqual ids("a", "f")
      }

      "does nothing for a step that isn't in the plan" in {
        ticked("a").tickUpTo("gone", example) shouldEqual ticked("a")
      }
    }

    "the next step to do" - {
      "is the first after the given one that isn't done" in {
        Completion.none.next(Some("a"), example) shouldEqual Some("b": Step.ID)
        ticked("b", "c").next(Some("a"), example) shouldEqual Some("loop": Step.ID)
        Completion.none.next(Some("group"), example) shouldEqual Some("a": Step.ID)
        Completion.none.next(Some("loop"), example) shouldEqual Some("f": Step.ID)
        Completion.none.next(Some("e"), example) shouldEqual Some("f": Step.ID)
      }

      "is the first in the plan if there's none after it, or no given step in the plan" in {
        ticked("a", "f").next(Some("loop"), example) shouldEqual Some("b": Step.ID)
        ticked("a").next(None, example) shouldEqual Some("b": Step.ID)
        ticked("a").next(Some("gone"), example) shouldEqual Some("b": Step.ID)
      }

      "is none once everything's done, or if the plan is empty" in {
        ticked("a", "b", "c", "loop", "f").next(Some("a"), example) shouldEqual None
        Completion.none.next(None, Forest.empty) shouldEqual None
      }
    }

    "on an empty plan" - {
      "changes nothing" in {
        Completion.none.done(Forest.empty) shouldEqual Set.empty
        Completion.none.tick("a", Forest.empty) shouldEqual Completion.none
        Completion.none.untick("a", Forest.empty) shouldEqual Completion.none
        Completion.none.tickUpTo("a", Forest.empty) shouldEqual Completion.none
      }
    }

    "in any plan, after ticking a step that can be ticked, it's done, and after unticking it, it isn't" in
      forAll(genPlan, genTicks) { (forest, ticks) =>
        val completion = Completion(ticks, last = None)
        forest.nodes.keys.filter(Completion.isTickable(_, forest)).foreach { id =>
          completion.tick(id, forest).isDone(id, forest) shouldBe true
          completion.untick(id, forest).isDone(id, forest) shouldBe false
        }
        val finished = forest.toList.lastOption.fold(completion)(completion.tickUpTo(_, forest))
        finished.done(forest) shouldEqual forest.nodes.keySet
        finished.next(None, forest) shouldEqual None
      }
  }

  /** The rules as they're put to players, without a care for speed */
  private def simplyDone(id: Step.ID, forest: Forest[Step.ID, Step], ticks: Set[Step.ID]): Boolean = {
    def repeats(id: Step.ID): Boolean = forest.nodes(id).repetitions != Repetitions.Fixed(1)
    val outermostFirst = forest.ancestors(id).reverse :+ id
    val descendants = forest.nodes.keySet.filter(forest.ancestors(_).contains(id))
    outermostFirst.find(repeats) match {
      case Some(outermost) => ticks.contains(outermost)
      case None if descendants.isEmpty => ticks.contains(id)
      case None => descendants.forall(simplyDone(_, forest, ticks))
    }
  }

  private lazy val genPlan: Gen[Forest[Step.ID, Step]] = {
    val repetitions = Gen.frequency(4 -> Repetitions.once, 1 -> Repetitions.Fixed(3), 1 -> Repetitions.Fixed(0), 1 -> full)
    // Each step goes under an earlier one, or at the top
    Gen.choose(0, 14).flatMap(n =>
      Gen.sequence[List[(Int, Repetitions)], (Int, Repetitions)]((0 until n).map(i => Gen.zip(Gen.choose(-1, i - 1), repetitions)))
    ).map { steps =>
      val children = steps.zipWithIndex.groupMap(_._1._1)(_._2)
      def tree(i: Int): Tree = Tree(i.toString, steps(i)._2, children.getOrElse(i, List.empty).map(tree))
      plan(children.getOrElse(-1, List.empty).map(tree)*)
    }
  }

  private lazy val genTicks: Gen[Set[Step.ID]] =
    Gen.someOf(0 to 15).map(_.map(i => Step.ID.fromString(i.toString)).toSet)
}
