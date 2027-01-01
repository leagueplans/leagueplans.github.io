package com.leagueplans.common.model

import io.circe.{Decoder, Encoder}

object AcceptedShops {
  val empty: AcceptedShops =
    AcceptedShops(nextID = 1, shops = Vector.empty, retired = Map.empty)

  given Decoder[AcceptedShops] =
    Decoder.forProduct3("nextID", "shops", "retired")(
      (nextID: Int, shops: Vector[Shop], retired: Vector[(Shop.ID, Option[Shop.ID])]) =>
        AcceptedShops(nextID, shops, retired.toMap)
    )

  given Encoder[AcceptedShops] =
    Encoder.forProduct3("nextID", "shops", "retired")(accepted =>
      // Sorted so that a scrape which changes nothing produces no diff
      (accepted.nextID, accepted.shops.sortBy(_.id), accepted.retired.toVector.sortBy((id, _) => id: Int))
    )
}

/** The shops that the app's are built from, and what the next scrape is compared against.
  *
  * @param nextID the ID to give the next new shop. It only ever rises, as plans refer to shops by ID.
  * @param retired the shops whose IDs are no longer in use, with the one that replaced each, if any did
  */
final case class AcceptedShops(nextID: Int, shops: Vector[Shop], retired: Map[Shop.ID, Option[Shop.ID]])
