package com.leagueplans.common.model

import io.circe.generic.semiauto.deriveCodec
import io.circe.{Codec, Decoder, Encoder}

object AcceptedItems {
  /** What became of an item whose ID is no longer in use */
  enum Retirement {
    /** The item is now another one, which is accepted or has gone, and was never merged itself */
    case MergedInto(item: Item.ID)
    /** Nothing took its place. Its last data is kept, so that plans can still show it. */
    case Gone(infobox: InfoboxKey, data: ItemData)
  }

  object Retirement {
    given Codec[Retirement] = deriveCodec
  }

  // Items are written as a list of triples rather than an object, since an InfoboxKey is a
  // structure and JSON object keys can only be strings.
  given Decoder[AcceptedItems] =
    Decoder.forProduct3("nextID", "items", "retired")(
      (nextID: Int, items: Vector[(InfoboxKey, Item.ID, ItemData)], retired: Vector[(Item.ID, Retirement)]) =>
        AcceptedItems(nextID, items, retired.toMap)
    )

  given Encoder[AcceptedItems] =
    Encoder.forProduct3("nextID", "items", "retired")(accepted =>
      // Sorted so that a scrape which changes nothing produces no diff
      (accepted.nextID, accepted.items.sortBy(_._1), accepted.retired.toVector.sortBy((id, _) => id: Int))
    )
}

/** The item data that review has accepted, which is what the app's items are built from and
  * what the next scrape is compared against: each wiki infobox, the ID we gave its item, and
  * what was scraped from it.
  *
  * [[nextID]] is the ID to hand out next, and only ever rises. Reusing the ID of a retired
  * item would silently repoint every plan that still referred to it at whatever unrelated
  * item next claimed the number, which is worse than leaving those plans pointing at
  * something that no longer exists. Some IDs were retired before [[retired]] was kept, so it
  * can't be worked out from the rest.
  *
  * [[retired]] says what became of the items whose IDs were retired since. A scrape is only
  * compared against [[items]], so they never show up in its changes.
  */
final case class AcceptedItems(
  nextID: Int,
  items: Vector[(InfoboxKey, Item.ID, ItemData)],
  retired: Map[Item.ID, AcceptedItems.Retirement]
) {
  def data: Vector[(InfoboxKey, ItemData)] =
    items.map((key, _, data) => key -> data)

  def ids: Map[InfoboxKey, Item.ID] =
    items.map((key, id, _) => key -> id).toMap
}
