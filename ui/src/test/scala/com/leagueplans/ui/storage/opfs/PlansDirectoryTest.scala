package com.leagueplans.ui.storage.opfs

import com.leagueplans.planformat.{PlanMetadata, SchemaVersion}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.plan.{Completion, Plan, Step}
import com.leagueplans.ui.model.player.mode.{Annihilation, Armageddon}
import com.leagueplans.ui.storage.model.{PlanID, PlanList, Rename, StepUpdates}
import com.leagueplans.uicommon.wrappers.opfs.FileSystemError.StorageQuotaExceeded
import com.leagueplans.uicommon.wrappers.opfs.{FileSystemError, MockDirectoryHandle}
import com.raquo.airstream.core.EventStream
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.Inspectors.forAll
import org.scalatest.{Assertion, EitherValues, OptionValues}

import scala.scalajs.js.Date
import scala.util.Using

final class PlansDirectoryTest extends AnyFreeSpec with Matchers with EitherValues with OptionValues {
  private val plan = Plan("Plan", Forest.empty, Armageddon.settings, Completion.none)

  /** The mock file system completes every operation as soon as it's asked to */
  private def run[T](stream: => EventStream[T]): T =
    Using(new ManualOwner) { owner =>
      var result = Option.empty[T]
      stream.foreach(value => result = Some(value))(using owner)
      result.value
    }(using _.killSubscriptions()).get

  private val parent = Step("Parent")
  private val child = Step("Child")
  private val family = Plan(
    "Family",
    Forest.from(Map(parent.id -> parent, child.id -> child), Map(parent.id -> List(child.id)), List(parent.id)),
    Armageddon.settings,
    Completion.none
  )

  /** A saved plan, last changed long ago */
  private final class Saved {
    val root = new MockDirectoryHandle
    val directory: PlansDirectory[MockDirectoryHandle] = PlansDirectory(root)
    val id: PlanID = run(directory.create(PlanMetadata(family.name, new Date(0), SchemaVersion.values.last), family)).value

    def files: MockDirectoryHandle = run(root.getSubDirectory(id)).value.value
    def stepFiles: MockDirectoryHandle = run(files.getSubDirectory("steps")).value.value

    def read(): Either[FileSystemError, Plan] =
      run(directory.read(id, (_, _) => ()))

    def update(updates: Update[Step.ID, Step]*): Unit =
      run(directory.applyUpdate(id, StepUpdates(updates.toList))).value: Unit

    def lastChanged: Double =
      run(directory.listPlans()).value.readable(id).timestamp.getTime()
  }

  "PlansDirectory" - {
    "listPlans" - {
      "lists plans whose metadata can't be read apart from the others" in {
        val root = new MockDirectoryHandle
        val directory = PlansDirectory(root)
        val readable = run(directory.create(PlanMetadata("Readable"), plan)).value
        val unreadable = run(directory.create(PlanMetadata("Unreadable"), plan)).value
        val unreadableHandle = run(root.getSubDirectory(unreadable)).value.value
        run(unreadableHandle.replaceFileContent("metadata.bin", "Not metadata")).value

        val plans = run(directory.listPlans()).value
        plans.readable.keySet shouldEqual Set(readable)
        plans.unreadable shouldEqual Set(unreadable)
      }
    }

    "create" - {
      "leaves nothing behind if the plan can't be saved in full" in {
        val step = Step("Step")
        val steps = Forest.from(Map(step.id -> step), Map.empty, List(step.id))
        val directory = PlansDirectory(new MockDirectoryHandle(canWrite = _ != s"${step.id}.bin"))

        run(directory.create(PlanMetadata("Too big"), plan.copy(steps = steps))).left.value shouldBe StorageQuotaExceeded
        run(directory.listPlans()).value shouldEqual PlanList(Map.empty, Set.empty)
      }
    }

    "read" - {
      "gives back the plan that was saved" in {
        Saved().read().value shouldEqual family
      }

      // Opened without the step, nothing would say that part of the plan is missing
      "refuses a plan with a step that can't be read" in {
        val saved = Saved()
        run(saved.stepFiles.replaceFileContent(s"${child.id}.bin", "Not a step")).value
        saved.read().isLeft shouldBe true
      }
    }

    "applyUpdate" - {
      "records when the plan was changed, whatever the change" in {
        List(
          StepUpdates(List(Update.UpdateData(child.id, child.deepCopy(description = "Changed")))),
          Annihilation.settings,
          Rename("Renamed")
        ).foreach { update =>
          val saved = Saved()
          saved.lastChanged shouldEqual 0
          run(saved.directory.applyUpdate(saved.id, update)).value
          withClue(update)(saved.lastChanged should be > 0.0)
        }
      }

      "keeps a file for each step in the plan, and no others" in {
        val saved = Saved()
        val added = Step("Added")

        saved.update(Update.AddNode(added.id, added))
        run(saved.stepFiles.listFiles()).value should contain theSameElementsAs List(parent, child, added).map(step => s"${step.id}.bin")

        saved.update(Update.RemoveLink(child.id, parent.id), Update.RemoveNode(child.id))
        run(saved.stepFiles.listFiles()).value should contain theSameElementsAs List(parent, added).map(step => s"${step.id}.bin")
      }
    }

    "delete" - {
      "leaves nothing behind" in {
        val saved = Saved()
        run(saved.directory.delete(saved.id)).value
        run(saved.root.listSubDirectories()).value shouldBe empty
      }

      "leaves nothing behind when the plan is too damaged to open" - {
        def test(damage: Saved => Unit): Assertion = {
          val saved = Saved()
          damage(saved)
          run(saved.directory.delete(saved.id)).value
          run(saved.root.listSubDirectories()).value shouldBe empty
        }

        "as each of its files is missing in turn" in
          forAll(run(Saved().files.listFiles()).value)(file => test(saved => run(saved.files.removeFile(file)).value))

        "as its steps are missing" in test(saved => run(saved.files.removeDirectory("steps")).value)

        "as each of its files can't be read in turn" in
          forAll(run(Saved().files.listFiles()).value)(file =>
            test(saved => run(saved.files.replaceFileContent(file, "nonsense")).value: Unit)
          )

        "as its folder is empty" in test { saved =>
          run(saved.root.removeDirectory(saved.id)).value
          run(saved.root.acquireSubDirectory(saved.id)).value: Unit
        }
      }
    }
  }
}
