package com.leagueplans.ui.storage

import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.planformat.PlanMetadata
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Completion, Plan, Step, StepDetails}
import com.leagueplans.ui.model.player.mode.Armageddon
import com.leagueplans.ui.storage.model.{PlanExport, StepMappings}
import com.leagueplans.ui.storage.opfs.PlanDirectory
import com.leagueplans.uicommon.wrappers.opfs.MockDirectoryHandle
import com.raquo.airstream.core.EventStream
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{EitherValues, OptionValues}

import scala.util.Using

final class ExportedPlanDecoderTest extends AnyFreeSpec with Matchers with EitherValues with OptionValues {
  private val parent = Step("Parent")
  private val child = Step("Child")
  private val plan = Plan(
    "Plan",
    Forest.from(List(parent, child).map(step => step.id -> step).toMap, Map(parent.id -> List(child.id)), List(parent.id)),
    Armageddon.settings,
    Completion(Set(child.id))
  )

  /** The mock file system completes every operation as soon as it's asked to */
  private def run[T](stream: => EventStream[T]): T =
    Using(new ManualOwner) { owner =>
      var result = Option.empty[T]
      stream.foreach(value => result = Some(value))(using owner)
      result.value
    }(using _.killSubscriptions()).get

  /** What's exported from a saved plan after changing the files that hold its steps */
  private def exportAfter(change: MockDirectoryHandle => Unit): PlanExport = {
    val root = new MockDirectoryHandle
    val directory = PlanDirectory(root)
    run(directory.create(PlanMetadata(plan.name), plan)).value
    change(run(root.acquireSubDirectory("steps")).value)
    run(directory.fetch(includeDamaged = false)).value
  }

  // Closing the app while a step is being added or deleted can leave its file behind
  private val withStrayStep = exportAfter(steps => run(steps.replaceFileContent("stray.bin", StepDetails("Stray"))).value: Unit)
  private val withUnreadableStray = exportAfter(steps => run(steps.replaceFileContent("stray.bin", "Not a step")).value: Unit)
  private val withStrayInStructure = {
    val exported = exportAfter(steps => run(steps.replaceFileContent("stray.bin", StepDetails("Stray"))).value: Unit)
    val stray = Step.ID.fromString("stray")
    exported.copy(mappings = Encoder.encode(StepMappings(plan.steps.toChildren + (stray -> List.empty), plan.steps.roots)))
  }
  private val withUnreadableStep = exportAfter(steps => run(steps.replaceFileContent(s"${child.id}.bin", "Not a step")).value: Unit)
  private val withMissingStep = exportAfter(steps => run(steps.removeFile(s"${child.id}.bin")).value)

  "ExportedPlanDecoder" - {
    "decodes a plan" in {
      run(ExportedPlanDecoder.decode(exportAfter(_ => ()))).value._2 shouldEqual plan
    }

    "ignores steps that the plan's structure doesn't mention" in {
      run(ExportedPlanDecoder.decode(withStrayStep)).value._2 shouldEqual plan
    }

    "ignores steps that the plan's structure only lists as having no substeps" in {
      run(ExportedPlanDecoder.decode(withStrayInStructure)).value._2 shouldEqual plan
    }

    "ignores them even if they can't be decoded" in {
      run(ExportedPlanDecoder.decode(withUnreadableStray)).value._2 shouldEqual plan
    }

    "keeps which steps are done, leaving out any that aren't in the plan" in {
      val deleted = Step.ID.fromString("deleted")
      val exported = exportAfter(_ => ()).copy(completion = Some(Encoder.encode(Completion(Set(child.id, deleted)))))
      run(ExportedPlanDecoder.decode(exported)).value._2.completion shouldEqual Completion(Set(child.id))
    }

    "has no steps done if that's missing, as in older files, or can't be decoded" in {
      List(None, Some(Encoder.encode("Not a completion"))).foreach { completion =>
        val decoded = run(ExportedPlanDecoder.decode(exportAfter(_ => ()).copy(completion = completion))).value._2
        decoded shouldEqual plan.copy(completion = Completion.none)
      }
    }

    "reconciles a damaged structure" in {
      val listedTwice = StepMappings(Map(parent.id -> List(child.id, child.id)), List(parent.id, child.id))
      val cyclic = StepMappings(Map(parent.id -> List(child.id), child.id -> List(parent.id)), List(parent.id))
      List(listedTwice, cyclic).foreach { mappings =>
        val damaged = exportAfter(_ => ()).copy(mappings = Encoder.encode(mappings))
        run(ExportedPlanDecoder.decode(damaged)).value._2 shouldEqual plan
      }
    }

    "leaves out a root that was lost along with its list of substeps, as opening the plan does" in {
      val withLostRoot = exportAfter(_ => ()).copy(mappings =
        Encoder.encode(StepMappings(plan.steps.toChildren, Step.ID.fromString("lost") +: plan.steps.roots))
      )
      run(ExportedPlanDecoder.decode(withLostRoot)).value._2 shouldEqual plan
    }

    "refuses a plan with a root that's saved, but can't be read and has lost its list of substeps" in {
      val lost = Step.ID.fromString("lost")
      val exported = exportAfter(_ => ())
      val withUnreadableRoot = exported.copy(
        mappings = Encoder.encode(StepMappings(plan.steps.toChildren, lost +: plan.steps.roots)),
        steps = exported.steps + (lost -> Encoder.encode("Not a step"))
      )
      run(ExportedPlanDecoder.decode(withUnreadableRoot)) shouldBe a[Left[?, ?]]
    }

    "refuses a plan with a step missing, which couldn't be opened once it was saved again" in {
      run(ExportedPlanDecoder.decode(withMissingStep)) shouldBe a[Left[?, ?]]
    }

    "refuses a plan with a step that can't be read, rather than leave the step out" in {
      run(ExportedPlanDecoder.decode(withUnreadableStep)) shouldBe a[Left[?, ?]]
    }
  }
}
