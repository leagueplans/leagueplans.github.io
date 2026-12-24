package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.common.model.{Item, RetiredItem}
import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Requirement, Step}
import com.leagueplans.ui.model.player.item.RetiredItems
import com.leagueplans.uicommon.dom.ToastHub
import com.leagueplans.uicommon.wrappers.Clipboard
import com.raquo.airstream.core.Observer
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.ExecutionContext
import scala.scalajs.js
import scala.scalajs.js.typedarray.AB2TA

final class StepClipboardTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private def forest(steps: Step*): Forest[Step.ID, Step] =
    Forest.from(steps.map(step => step.id -> step).toMap, Map.empty, steps.map(_.id).toList)

  /** Stands in for the browser's clipboard, after a step has been copied to it */
  private def clipboardHolding(step: Step): Clipboard[StepClipboard.Contents] = {
    val contents: StepClipboard.Contents = (Clipboard.Operation.Copy, forest(step))
    val blob = new dom.Blob(js.Array(Encoder.encode(contents).getBytes.toTypedArray))
    val item = js.Dynamic.literal(
      getType = (_ => js.Promise.resolve(blob)): js.Function1[String, js.Promise[dom.Blob]]
    )
    val browserClipboard = js.Dynamic.literal(
      read = (() => js.Promise.resolve(js.Array(item))): js.Function0[js.Promise[js.Array[js.Object & js.Dynamic]]]
    )
    new Clipboard(browserClipboard.asInstanceOf[dom.Clipboard], "step", Decoder.decodeMessage)
  }

  "StepClipboard" - {
    "replaces merged items in what it pastes, which may be from a tab with older data" in {
      val (old, current) = (Item.ID(1), Item.ID(2))
      def holds(item: Item.ID): Requirement = Requirement.Holds(item, Requirement.Where.Inventory)

      val target = Step("target")
      val owner = new ManualOwner
      val forester = Forester(forest(target), Observer.empty)
      forester.signal.foreach(_ => ())(using owner)
      val clipboard = new StepClipboard(
        forester,
        RetiredItems(List(RetiredItem.MergedInto(old, current))),
        ToastHub.Publisher(EventBus[ToastHub.Toast]().writer),
        clipboardHolding(Step("copied").deepCopy(requirements = List(holds(old))))
      )

      clipboard.paste(target.id).toFuture.map { _ =>
        val pasted = forester.signal.now().children(target.id)
        owner.killSubscriptions()
        pasted.map(_.requirements) shouldEqual List(List(holds(current)))
      }
    }
  }
}
