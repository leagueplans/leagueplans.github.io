package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.common.model.{Item, RetiredItem}
import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Requirement, Step}
import com.leagueplans.ui.model.player.item.RetiredItems
import com.leagueplans.ui.storage.model.PlanID
import com.leagueplans.uicommon.dom.ToastHub
import com.leagueplans.uicommon.wrappers.Clipboard
import com.raquo.airstream.core.Observer
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.ownership.ManualOwner
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.BeforeAndAfterAll
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ListBuffer
import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.typedarray.AB2TA

final class StepClipboardTest extends AsyncFreeSpec with Matchers with BeforeAndAfterAll {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val global = js.Dynamic.global.globalThis

  // Tests run without a browser, which would have this
  override protected def beforeAll(): Unit =
    global.updateDynamic("ClipboardItem")(js.eval(
      "(class { constructor(contents) { this.contents = contents } getType(type) { return this.contents[type] } })"
    ).asInstanceOf[js.Any])

  override protected def afterAll(): Unit =
    js.special.delete(global, "ClipboardItem")

  private def failure(name: String): js.Promise[Nothing] =
    js.Promise.reject(js.Dynamic.newInstance(global.DOMException)("", name))

  /** Stands in for the browser's clipboard */
  private def browserClipboard(): dom.Clipboard = {
    var contents = js.Array[js.Any]()
    toClipboard(
      read = () => js.Promise.resolve(contents),
      write = { items => contents = items; js.Promise.resolve(()) }
    )
  }

  private def failingClipboard(error: String): dom.Clipboard =
    toClipboard(read = () => failure(error), write = _ => failure(error))

  private def toClipboard(
    read: js.Function0[js.Promise[js.Array[js.Any]]],
    write: js.Function1[js.Array[js.Any], js.Promise[Unit]]
  ): dom.Clipboard =
    js.Dynamic.literal(read = read, write = write).asInstanceOf[dom.Clipboard]

  private val chop = Step("Chop logs")
  private val burn = Step("Burn logs")
  private val plan = Forest.from(
    List(chop, burn).map(step => step.id -> step).toMap,
    Map(chop.id -> List.empty, burn.id -> List.empty),
    List(chop.id, burn.id)
  )

  /** The plan's roots, each with its substeps, and the titles of the toasts shown */
  private def resultOf(clipboard: dom.Clipboard)(
    f: StepClipboard => js.Promise[Unit]
  ): Future[(List[(String, List[String])], List[String])] = {
    val owner = ManualOwner()
    val forester = Forester(plan, Observer.empty)
    forester.signal.foreach(_ => ())(using owner)
    val toasts = EventBus[ToastHub.Toast]()
    val titles = ListBuffer.empty[String]
    toasts.events.foreach(toast => titles += toast.title)(using owner)

    f(new StepClipboard(
      PlanID.generate(),
      forester,
      RetiredItems.none,
      ToastHub.Publisher(toasts.writer),
      new Clipboard(clipboard, "step", Decoder.decodeMessage)
    )).toFuture.map { _ =>
      val result = forester.signal.now()
      owner.killSubscriptions()
      (result.roots.map(id => describe(result, id) -> result.children(id).map(_.description)), titles.toList)
    }
  }

  private def describe(forest: Forest[Step.ID, Step], id: Step.ID): String =
    forest.get(id).fold("")(_.description)

  private def forest(steps: Step*): Forest[Step.ID, Step] =
    Forest.from(steps.map(step => step.id -> step).toMap, Map.empty, steps.map(_.id).toList)

  /** Stands in for the browser's clipboard, after a step has been copied to it */
  private def clipboardHolding(step: Step): Clipboard[StepClipboard.Contents] = {
    val contents: StepClipboard.Contents = (Clipboard.Operation.Copy, forest(step), PlanID.generate())
    val blob = new dom.Blob(js.Array(Encoder.encode(contents).getBytes.toTypedArray))
    new Clipboard(browserClipboardHolding(blob), "step", Decoder.decodeMessage)
  }

  private def browserClipboardHolding(blob: dom.Blob): dom.Clipboard = {
    val item = js.Dynamic.literal(
      getType = (_ => js.Promise.resolve(blob)): js.Function1[String, js.Promise[dom.Blob]]
    )
    js.Dynamic.literal(
      read = (() => js.Promise.resolve(js.Array(item))): js.Function0[js.Promise[js.Array[js.Object & js.Dynamic]]]
    ).asInstanceOf[dom.Clipboard]
  }

  "StepClipboard" - {
    val unchanged = List("Chop logs" -> List.empty, "Burn logs" -> List.empty)

    "pastes a copy of what was copied" in {
      resultOf(browserClipboard())(clipboard =>
        clipboard.copy(chop.id).`then`[Unit](_ => clipboard.paste(burn.id))
      ).map(_ shouldEqual (List("Chop logs" -> List.empty, "Burn logs" -> List("Chop logs")), List("Copied “Chop logs”")))
    }

    "moves what was cut from the same plan" in {
      resultOf(browserClipboard())(clipboard =>
        clipboard.cut(chop.id).`then`[Unit](_ => clipboard.paste(burn.id))
      ).map(_ shouldEqual (List("Burn logs" -> List("Chop logs")), List("Paste “Chop logs” where you want it")))
    }

    "refuses to paste a cut step inside itself" in {
      resultOf(browserClipboard())(clipboard =>
        clipboard.cut(chop.id).`then`[Unit](_ => clipboard.paste(chop.id))
      ).map(_ shouldEqual (unchanged, List("Paste “Chop logs” where you want it", "Couldn't paste the step")))
    }

    "leaves the plan's own step alone when pasting the same one cut from a copy of the plan" in {
      val shared = browserClipboard()
      resultOf(shared)(_.cut(chop.id)).flatMap(_ =>
        resultOf(shared)(_.paste(burn.id))
      ).map(_ shouldEqual (List("Chop logs" -> List.empty, "Burn logs" -> List("Chop logs")), List.empty))
    }

    "says so when the browser doesn't allow" - {
      "copying" in {
        resultOf(failingClipboard("NotAllowedError"))(_.copy(chop.id))
          .map(_ shouldEqual (unchanged, List("Couldn't copy to the clipboard")))
      }

      "cutting" in {
        resultOf(failingClipboard("NotAllowedError"))(_.cut(chop.id))
          .map(_ shouldEqual (unchanged, List("Couldn't copy to the clipboard")))
      }

      "pasting" in {
        resultOf(failingClipboard("NotAllowedError"))(_.paste(chop.id))
          .map(_ shouldEqual (unchanged, List("Couldn't paste the step")))
      }
    }

    // Chrome fails like this when the clipboard is empty
    "says nothing when there's nothing to paste" in {
      resultOf(failingClipboard("DataError"))(_.paste(chop.id)).map(_ shouldEqual (unchanged, List.empty))
    }

    "says so when a step was copied by a version of the site that this one can't read" in {
      resultOf(browserClipboardHolding(new dom.Blob(js.Array(Array[Byte](127, 1).toTypedArray))))(_.paste(chop.id))
        .map(_ shouldEqual (unchanged, List("Couldn't paste the step")))
    }

    "replaces merged items in what it pastes, which may be from a tab with older data" in {
      val (old, current) = (Item.ID(1), Item.ID(2))
      def holds(item: Item.ID): Requirement = Requirement.Holds(item, Requirement.Where.Inventory)

      val target = Step("target")
      val owner = new ManualOwner
      val forester = Forester(forest(target), Observer.empty)
      forester.signal.foreach(_ => ())(using owner)
      val clipboard = new StepClipboard(
        PlanID.generate(),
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
