package com.leagueplans.scraper.wiki.model

import cats.data.NonEmptyList
import com.leagueplans.common.model.Item

/** @param ids those of the live game first, and otherwise from lowest to highest */
final case class ItemInfobox(
  ids: List[WikiItem.GameID],
  imageBins: NonEmptyList[(Item.Image.Bin, PageDescriptor.Name.File)],
  examine: String,
  bankable: Item.Bankable,
  stackable: Boolean,
  noteable: Boolean
)
