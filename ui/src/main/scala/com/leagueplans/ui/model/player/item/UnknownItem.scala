package com.leagueplans.ui.model.player.item

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item}

/** Stands in for an item that there's no data for, so that a plan which uses one still works. The
  * plan could have been made with newer data than this, such as in another tab.
  *
  * It can be stacked, noted, and banked, so that not knowing any better doesn't lead to problems of
  * its own, such as a full inventory. It doesn't say which slot it's worn in, so the code that asks
  * takes the plan's word for it.
  */
object UnknownItem {
  // The wiki's page IDs start from 1
  private val infobox = InfoboxKey(pageID = 0, version = List.empty)

  /** What's wrong with a part of a plan that uses one */
  val problem: String = "This plan uses an item that this version of the planner doesn't know"

  // Relative to the folder of item icons
  private val icon = Item.Image.Path("../unknown-item.svg")

  def apply(id: Item.ID): Item =
    Item(
      id,
      gameID = None,
      name = s"Unknown item #$id",
      examine = "",
      images = NonEmptyList.one((Item.Image.Bin(1), icon)),
      bankable = Item.Bankable.Yes(stacks = true),
      stackable = true,
      noteable = true,
      equipmentType = None,
      infobox = infobox
    )

  /** Whether an item is a stand-in */
  def is(item: Item): Boolean =
    item.infobox == infobox
}
