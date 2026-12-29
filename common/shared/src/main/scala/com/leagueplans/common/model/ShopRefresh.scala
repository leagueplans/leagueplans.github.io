package com.leagueplans.common.model

/** What a player does to fill a shop's stock again, which depends on the game mode */
enum ShopRefresh {
  /** Changing to another world, where the shop has stock of its own */
  case World
  /** Closing the shop and opening it again */
  case Reopen
  /** Each click to buy, as the shop is full again straight after */
  case Click
}
