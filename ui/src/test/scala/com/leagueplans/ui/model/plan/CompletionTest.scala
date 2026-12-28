package com.leagueplans.ui.model.plan

import com.leagueplans.codec.codecs.CodecSpec
import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.common.forest.ForestResolver
import com.leagueplans.ui.model.plan.StopCondition.Comparison
import org.scalacheck.Gen
import org.scalatestplus.scalacheck.ScalaCheckDrivenPropertyChecks

import scala.language.implicitConversions

final class CompletionTest extends CodecSpec with ScalaCheckDrivenPropertyChecks {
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

  private def change(forest: Forest[Step.ID, Step])(updates: Update[Step.ID, Step]*): Forest[Step.ID, Step] =
    ForestResolver.resolve(forest, updates.toList)

  private def repeat(id: String, repetitions: Repetitions): Update[Step.ID, Step] =
    Update.UpdateData(id, example.nodes(id).deepCopy(repetitions = repetitions))

  private def ticked(steps: String*): Completion = Completion(ids(steps*))

  "Completion" - {
    "encoding values to and decoding values from an expected encoding" - {
      "with no steps ticked" in testRoundTripSerialisation(Completion.none, Decoder.decodeMessage, Array.empty[Byte])

      "with a step ticked" in testRoundTripSerialisation(
        Completion(ids("id")),
        Decoder.decodeMessage,
        Array[Byte](0b11, 0b10) ++ Encoder.encode(Step.ID.fromString("id")).getBytes
      )
    }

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
        val completion = Completion(ticks)
        val done = completion.done(forest)
        done shouldEqual forest.nodes.keySet.filter(completion.isDone(_, forest))
        done shouldEqual forest.nodes.keySet.filter(simplyDone(_, forest, ticks))
      }
    }

    "changing the plan" - {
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

      "a step that gains substeps goes by them, and by its own tick again if that's undone" in {
        val nested = change(example)(Update.AddLink("f", "a"))
        ticked("a").afterEdit(example, nested).done(nested) shouldEqual Set.empty
        ticked("a").afterEdit(example, nested).done(example) shouldEqual ids("a")
      }

      "bringing back a deleted step brings back its tick" in {
        val deleted = change(example)(Update.RemoveNode("f"))
        all.done(deleted) should not contain ("f": Step.ID)
        all.done(change(deleted)(Update.AddNode("f", example.nodes("f")))) should contain("f": Step.ID)
      }
    }

    "after an edit" - {
      def doneAfter(completion: Completion, before: Forest[Step.ID, Step])(updates: Update[Step.ID, Step]*): Set[Step.ID] = {
        val after = change(before)(updates*)
        completion.afterEdit(before, after).done(after)
      }

      "a step that loses its last substep" - {
        val nested = change(example)(Update.AddLink("f", "a"))
        val deleteLast = List(Update.RemoveLink("f": Step.ID, "a": Step.ID), Update.RemoveNode("f": Step.ID))

        "stays not done, even if it was ticked before it had any" in {
          doneAfter(ticked("a"), nested)(deleteLast*) shouldEqual Set.empty
          doneAfter(ticked("a").tick("f", nested).untick("f", nested), nested)(deleteLast*) shouldEqual Set.empty
        }

        "stays done, along with the steps it's inside" in {
          doneAfter(ticked("f"), nested)(deleteLast*) shouldEqual ids("a")
          doneAfter(ticked("f", "b", "c"), nested)(deleteLast*) shouldEqual ids("a", "b", "c", "inner", "group")
        }

        "is the same if the substep is moved out" in {
          doneAfter(ticked("a"), nested)(Update.RemoveLink("f", "a")) shouldEqual Set.empty
          doneAfter(ticked("f"), nested)(Update.RemoveLink("f", "a")) shouldEqual ids("a", "f")
        }
      }

      "a step that loses a substep, but not its last, goes by the rest" in {
        doneAfter(ticked("b"), example)(Update.RemoveLink("c", "inner"), Update.RemoveNode("c")) shouldEqual ids("b", "inner")
      }

      "a step that starts repeating stays done, or not done" in {
        doneAfter(ticked("b", "c"), example)(repeat("inner", Repetitions.Fixed(3))) shouldEqual ids("b", "c", "inner")
        doneAfter(ticked("inner", "b"), example)(repeat("inner", full)) shouldEqual Set.empty
      }

      "a step that stops repeating stays done, or not done" in {
        doneAfter(ticked("loop"), example)(repeat("loop", Repetitions.once)) shouldEqual ids("loop", "d", "nested", "e")
        doneAfter(ticked("d", "nested"), example)(repeat("loop", Repetitions.once)) shouldEqual Set.empty
      }

      "a step that's part done is still part done once it has started and stopped repeating" in {
        val looped = change(example)(repeat("inner", Repetitions.Fixed(3)))
        val completion = ticked("b").afterEdit(example, looped)
        completion.done(looped) shouldEqual Set.empty
        completion.afterEdit(looped, example).done(example) shouldEqual ids("b")
      }

      "a step that's moved out of a repeated one stays done" in {
        doneAfter(ticked("loop"), example)(Update.RemoveLink("d", "loop")) shouldEqual ids("loop", "d", "nested", "e")
        doneAfter(ticked("loop"), example)(Update.RemoveLink("nested", "loop")) shouldEqual ids("loop", "d", "nested", "e")
      }

      "every step stays done, or not done, in any plan where one stops or starts repeating, or loses all its substeps" in
        forAll(genPlan, genTicks) { (forest, ticks) =>
          val completion = Completion(ticks)
          val before = completion.done(forest)
          forest.nodes.keys.foreach { id =>
            val inside = forest.subforest(id).nodes.keySet
            val opposite = if (forest.nodes(id).repetitions == Repetitions.once) Repetitions.Fixed(3) else Repetitions.once
            val links = forest.toChildren(id).map(Update.RemoveLink(_, id))
            List(
              change(forest)(Update.UpdateData(id, forest.nodes(id).deepCopy(repetitions = opposite))),
              // The substeps end up at the top of the plan, which doesn't affect the other steps
              change(forest)(links*)
            ).foreach(after =>
              completion.afterEdit(forest, after).done(after) -- inside shouldEqual before -- inside
            )
          }
        }
    }

    "ticking" - {
      "a step ticks it" in {
        Completion.none.tick("f", example) shouldEqual ticked("f")
        Completion.none.tick("loop", example) shouldEqual ticked("loop")
      }

      "a group ticks everything inside it that can be" in {
        Completion.none.tick("group", example) shouldEqual ticked("a", "b", "c")
      }

      "a step that's inside a repeated one, or isn't in the plan, does nothing" in {
        val completion = ticked("a")
        List("d", "nested", "e", "gone").foreach(completion.tick(_, example) shouldEqual completion)
      }
    }

    "unticking" - {
      val all = ticked("a", "b", "c", "loop", "f")

      "a step clears it, and nothing after it" in {
        all.untick("a", example) shouldEqual ticked("b", "c", "loop", "f")
      }

      "a group clears everything inside it" in {
        all.untick("group", example) shouldEqual ticked("loop", "f")
      }

      "a step clears the ticks being ignored in it too, so they can't come back" in {
        ticked("group", "inner", "b", "loop").untick("group", example) shouldEqual ticked("loop")
        ticked("loop", "d", "nested", "e", "f").untick("loop", example) shouldEqual ticked("f")
      }

      "a step that's inside a repeated one, or isn't in the plan, does nothing" in {
        val completion = ticked("a", "loop", "d", "nested", "e", "gone")
        List("d", "nested", "e", "gone").foreach(completion.untick(_, example) shouldEqual completion)
      }
    }

    "ticking everything up to a step" - {
      "ticks what's before it in the plan, and the step" in {
        Completion.none.tickUpTo("b", example) shouldEqual ticked("a", "b")
        Completion.none.tickUpTo("f", example) shouldEqual ticked("a", "b", "c", "loop", "f")
      }

      "ticks everything in the step" in {
        Completion.none.tickUpTo("inner", example) shouldEqual ticked("a", "b", "c")
      }

      "ticks the repeated step that the step is in, as that's before it" in {
        Completion.none.tickUpTo("d", example) shouldEqual ticked("a", "b", "c", "loop")
      }

      "keeps what's already ticked after it" in {
        ticked("f").tickUpTo("a", example) shouldEqual ticked("a", "f")
      }

      "does nothing for a step that isn't in the plan" in {
        ticked("a").tickUpTo("gone", example) shouldEqual ticked("a")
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
        val completion = Completion(ticks)
        forest.nodes.keys.filter(Completion.isTickable(_, forest)).foreach { id =>
          completion.tick(id, forest).isDone(id, forest) shouldBe true
          completion.untick(id, forest).isDone(id, forest) shouldBe false
        }
        val finished = forest.toList.lastOption.fold(completion)(completion.tickUpTo(_, forest))
        finished.done(forest) shouldEqual forest.nodes.keySet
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
