package com.leagueplans.ui.storage.opfs

import com.leagueplans.ui.model.common.forest.{Forest, ForestInterpreter, ForestResolver}
import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.plan.{Plan, Step, StepDetails}
import com.leagueplans.ui.model.player.mode.Armageddon
import com.leagueplans.ui.storage.model.{PlanMetadata, Rename, StepMappings, StepUpdates}
import com.leagueplans.uicommon.wrappers.opfs.MockDirectoryHandle
import com.raquo.airstream.core.EventStream
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{EitherValues, OptionValues}

import scala.collection.mutable
import scala.util.Using

final class PlanDirectoryTest extends AnyFreeSpec with Matchers with EitherValues with OptionValues {
  private val mappingsFileName = "step-mappings.bin"
  private val steps = List(Step("1"), Step("2"), Step("3"))
  private val List(id1, id2, id3) = steps.map(_.id): @unchecked

  private val plan = Plan(
    "Original",
    Forest.from(steps.map(step => step.id -> step).toMap, Map.empty, steps.map(_.id)),
    Armageddon.settings
  )

  /** The mock file system completes every operation as soon as it's asked to */
  private def run[T](stream: => EventStream[T]): T =
    Using(new ManualOwner) { owner =>
      var result = Option.empty[T]
      stream.foreach(value => result = Some(value))(using owner)
      result.value
    }(using _.killSubscriptions()).get

  private def createDirectory(): PlanDirectory[MockDirectoryHandle] = {
    val directory = PlanDirectory(new MockDirectoryHandle)
    run(directory.create(PlanMetadata(plan.name), plan)).value
    directory
  }

  /** A plan whose steps are all saved, but whose structure has been replaced */
  private def createDamagedDirectory(mappings: StepMappings): (MockDirectoryHandle, PlanDirectory[MockDirectoryHandle]) = {
    val underlying = new MockDirectoryHandle
    val directory = PlanDirectory(underlying)
    run(directory.create(PlanMetadata(plan.name), plan)).value
    run(underlying.replaceFileContent(mappingsFileName, mappings)).value
    (underlying, directory)
  }

  "PlanDirectory" - {
    "readPlan" - {
      "reports the number of steps before reading any, then as each is read" in {
        val directory = createDirectory()
        val progress = mutable.ListBuffer.empty[(Int, Int)]

        run(directory.readPlan((read, total) => progress += read -> total)).value
        progress.toList shouldEqual List(0 -> 3, 1 -> 3, 2 -> 3, 3 -> 3)
      }

      "reconciles a damaged structure, without saving it" in {
        val damaged = StepMappings(Map(id1 -> List(id3, id3), id2 -> List(id3), id3 -> List.empty), List(id1, id2))
        val (underlying, directory) = createDamagedDirectory(damaged)

        val opened = run(directory.readPlan((_, _) => ())).value.steps
        opened shouldEqual Forest.from(plan.steps.nodes, Map(id1 -> List(id3)), List(id1, id2))
        run(underlying.read[StepMappings](mappingsFileName)).value shouldEqual damaged
      }

      "opens without a root whose file is missing, if its list of substeps is too" in {
        val missing = Step.ID.fromString("missing")
        val (_, directory) = createDamagedDirectory(
          StepMappings(plan.steps.toChildren, missing +: plan.steps.roots)
        )
        run(directory.readPlan((_, _) => ())).value.steps shouldEqual plan.steps
      }

      "refuses a plan with the file of any other step missing" in {
        val missing = Step.ID.fromString("missing")
        val (_, asRoot) = createDamagedDirectory(
          StepMappings(plan.steps.toChildren + (missing -> List.empty), missing +: plan.steps.roots)
        )
        run(asRoot.readPlan((_, _) => ())) shouldBe a[Left[?, ?]]
        val (_, asSubstep) = createDamagedDirectory(
          StepMappings(plan.steps.toChildren + (id1 -> List(missing)), plan.steps.roots)
        )
        run(asSubstep.readPlan((_, _) => ())) shouldBe a[Left[?, ?]]
      }
    }

    "fetch" - {
      "ignores files that the browser left behind in place of the steps they're named after" in {
        val underlying = new MockDirectoryHandle
        val directory = PlanDirectory(underlying)
        run(directory.create(PlanMetadata(plan.name), plan)).value
        val stepFiles = run(underlying.acquireSubDirectory("steps")).value
        steps.foreach(step => run(stepFiles.replaceFileContent(s"${step.id}.bin.tmp.crswap", "Not a step")).value)

        List(true, false).foreach { includeDamaged =>
          val fetched = run(directory.fetch(includeDamaged)).value
          fetched.steps.map((id, encoding) => id -> encoding.as[StepDetails].value) shouldEqual
            steps.map(step => step.id -> step.details).toMap
        }
      }
    }

    "applyUpdate" - {
      "renames the plan" in {
        val directory = createDirectory()

        run(directory.applyUpdate(Rename("Renamed"))).value
        run(directory.readMetadata()).value.name shouldEqual "Renamed"
        run(directory.readPlan((_, _) => ())).value.steps.nodes shouldEqual plan.steps.nodes
      }

      "keeps the plan's name when it's another kind of update" in {
        val directory = createDirectory()

        run(directory.applyUpdate(StepUpdates(List.empty))).value
        run(directory.applyUpdate(Armageddon.settings)).value
        run(directory.readMetadata()).value.name shouldEqual "Original"
      }

      "adds a substep to a step that a damaged plan doesn't list" in {
        // The plan still opens, as all its steps are there
        val (_, directory) = createDamagedDirectory(StepMappings(Map(id1 -> List(id2)), List(id1, id3)))
        run(directory.readPlan((_, _) => ())).value.steps shouldEqual
          Forest.from(plan.steps.nodes, Map(id1 -> List(id2)), List(id1, id3))

        val update = StepUpdates(List(Update.RemoveLink(steps(1).id, steps.head.id), Update.AddLink(steps(1).id, steps(2).id)))
        run(directory.applyUpdate(update)).value
        val saved = run(directory.readPlan((_, _) => ())).value.steps
        saved.toChildren(steps.head.id) shouldEqual List.empty
        saved.toChildren(steps(2).id) shouldEqual List(steps(1).id)
      }

      "applies an edit to the same structure as the plan was opened with" in {
        // 3 is opened beneath 1. Moving it has to take it from 2 as well, or it would go back there
        // the next time the plan was opened.
        val (underlying, directory) = createDamagedDirectory(
          StepMappings(Map(id1 -> List(id3), id2 -> List(id3), id3 -> List.empty), List(id1, id2))
        )
        val opened = run(directory.readPlan((_, _) => ())).value.steps
        val updates = ForestInterpreter(opened).move(id3, None)

        run(directory.applyUpdate(StepUpdates(updates))).value
        val expected = ForestResolver.resolve(opened, updates)
        expected.roots shouldEqual List(id1, id2, id3)
        run(directory.readPlan((_, _) => ())).value.steps shouldEqual expected
        run(underlying.read[StepMappings](mappingsFileName)).value shouldEqual
          StepMappings(expected.toChildren, expected.roots)
      }
    }
  }
}
