package com.leagueplans.common.model

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

/** An item that's no longer in the game, whose ID saved plans may still hold. It's what the app
  * reads, worked out from the retired items in [[AcceptedItems]] as its [[Item]]s are from the
  * accepted ones. */
enum RetiredItem {
  /** The item is now another one. That's never an item that was merged itself, so it takes at most
    * one step to follow, but it may be one that has gone. */
  case MergedInto(id: Item.ID, into: Item.ID)
  /** Nothing took the item's place. It's as it was when it was last seen. */
  case Gone(item: Item)
}

object RetiredItem {
  given Codec[RetiredItem] = deriveCodec
}
