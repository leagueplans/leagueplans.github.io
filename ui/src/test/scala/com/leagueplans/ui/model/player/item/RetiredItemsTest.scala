package com.leagueplans.ui.model.player.item

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, RetiredItem}
import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.plan.Effect.AddItem
import com.leagueplans.ui.model.plan.{EffectList, ItemChange, Step}
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.mode.MainGame
import com.raquo.airstream.core.Observer
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ListBuffer
import scala.util.Using

final class RetiredItemsTest extends AnyFreeSpec with Matchers {
  private def item(id: Int): Item =
    Item(
      Item.ID(id),
      gameID = None,
      name = s"Item $id",
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path(s"$id/1.png"))),
      Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = true,
      equipmentType = None,
      infobox = InfoboxKey(id, List.empty)
    )

  private val (live, gone, merged, mergedIntoGone) = (Item.ID(1), Item.ID(2), Item.ID(3), Item.ID(4))

  private val retired = RetiredItems(List(
    RetiredItem.MergedInto(merged, live),
    RetiredItem.MergedInto(mergedIntoGone, gone),
    RetiredItem.Gone(item(2))
  ))

  private def step(id: String, item: Item.ID): Step =
    Step(id).deepCopy(
      id = Step.ID.fromString(id),
      directEffects = EffectList(List(AddItem(item, ItemChange.By(1), Kind.Inventory, note = false)))
    )

  private def forest(root: Step, child: Step): Forest[Step.ID, Step] =
    Forest.from(Map(root.id -> root, child.id -> child), Map(root.id -> List(child.id)), List(root.id))

  "RetiredItems" - {
    "says what an ID stands for now" in {
      List(live, gone, merged, mergedIntoGone, Item.ID(99)).map(retired.current) shouldEqual
        List(live, gone, live, gone, Item.ID(99))
    }

    "remembers only what's gone" in {
      List(live, merged, Item.ID(99)).flatMap(retired.whenLastSeen) shouldEqual List.empty
      List(gone, mergedIntoGone).flatMap(retired.whenLastSeen) shouldEqual List(item(2), item(2))
    }

    "replaces merged items in" - {
      "every step of a plan, substeps included" in {
        retired.replaceMerged(forest(step("root", merged), step("child", mergedIntoGone))) shouldEqual
          forest(step("root", live), step("child", gone))
      }

      "changes to steps, such as from another tab" in {
        val before = step("step", merged)
        val after = step("step", live)
        val others = List(
          Update.RemoveNode(before.id),
          Update.AddLink(before.id, before.id),
          Update.RemoveLink(before.id, before.id),
          Update.Reorder(List(before.id), None)
        )
        (Update.AddNode(before.id, before) :: Update.UpdateData(before.id, before) :: others).map(retired.replaceMerged) shouldEqual
          (Update.AddNode(after.id, after) :: Update.UpdateData(after.id, after) :: others)
      }

      "what a player holds, counting them with the item they became" in {
        def player(contents: ((Item.ID, Boolean), Int)*) =
          MainGame.initialPlayer.copy(depositories = Map(Kind.Bank -> Depository(contents.toMap, Kind.Bank)))

        retired.replaceMerged(
          player((live, false) -> 2, (merged, false) -> 3, (merged, true) -> 4, (mergedIntoGone, false) -> 5)
        ) shouldEqual player((live, false) -> 5, (live, true) -> 4, (gone, false) -> 5)
      }
    }

    "saves nothing until a step is edited, and then only that step" in {
      val saved = ListBuffer.empty[List[Update[Step.ID, Step]]]
      Using(new ManualOwner) { owner =>
        val forester = Forester(
          retired.replaceMerged(forest(step("root", merged), step("child", merged))),
          Observer(saved.addOne(_): Unit)
        )
        forester.signal.foreach(_ => ())(using owner)
        saved.toList shouldEqual List.empty

        val renamed = step("child", live).deepCopy(description = "renamed")
        forester.update(renamed.id, _.deepCopy(description = "renamed"))
        saved.toList shouldEqual List(List(Update.UpdateData(renamed.id, renamed)))
      }(using _.killSubscriptions()).get
    }
  }
}
