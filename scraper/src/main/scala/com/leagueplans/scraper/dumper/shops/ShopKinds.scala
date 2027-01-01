package com.leagueplans.scraper.dumper.shops

import com.leagueplans.scraper.wiki.model.ShopPage
import io.circe.{Decoder, HCursor}

/** What sort of shop each is, for browsing.
  *
  * It mostly comes from the icon that the game's map shows, which is missing for some shops and
  * misleads for others.
  */
private[shops] object ShopKinds {
  /** A row of `Bucket:Infobox_bonuses`, which is one version of something that can be worn
    *
    * @param item the item's page, with its version after a `#`
    */
  final case class Equipment(item: String, slot: String, combatStyle: Option[String])

  object Equipment {
    /** The columns that a query has to select */
    val columns: List[String] = List("page_name_sub", "equipment_slot", "combat_style")

    given Decoder[Equipment] =
      (c: HCursor) =>
        for {
          item <- c.get[String]("page_name_sub")
          slot <- c.get[Option[String]]("equipment_slot")
          style <- c.get[Option[String]]("combat_style")
        } yield Equipment(item, slot.getOrElse("").toLowerCase, style.map(_.toLowerCase))
  }

  /** What a shop sells, as far as its kind goes */
  final case class Stock(displayNames: List[String], equipment: List[Equipment], takesCoins: Boolean, takesAnything: Boolean)

  private val melee = "Melee weapons"
  private val archery = "Archery"
  private val armour = "Armour"

  private val byIcon: Map[String, String] =
    List(
      "General stores" -> List("General store"),
      "Pubs" -> List("Pub"),
      "Food and cooking" ->
        List("Food shop", "Cookery shop", "Spice shop", "Vegetable shop", "Kebab shop", "Tea trader", "Wine trader", "Cooking range"),
      "Fishing" -> List("Fishing shop"),
      melee -> List("Sword shop", "Axe shop", "Scimitar shop", "Mace shop"),
      archery -> List("Archery shop"),
      "Magic" -> List("Magic shop", "Staff shop"),
      armour ->
        List("Platebody shop", "Shield shop", "Helmet shop", "Platelegs shop", "Chainbody shop", "Plateskirt shop"),
      "Clothes, silk, and fur" -> List("Clothes shop", "Fur trader", "Silk trader", "Dye trader"),
      "Mining" -> List("Mining shop"),
      "Farming" -> List("Farming shop", "Garden supplier"),
      "Crafting" -> List("Crafting shop", "Gem shop", "Silver shop", "Jewellery shop"),
      "Building" -> List("Stonemason", "Sawmill"),
      "Herblore" -> List("Herbalist", "Apothecary"),
      "Hunter" -> List("Hunter shop"),
      "Slayer" -> List("Slayer Master"),
      "Rewards" -> List(
        "Minigame",
        "Minigame map",
        "Bounty Hunter trader",
        "Leagues Tutor",
        "Distraction & Diversion",
        "Speedrunning shop",
        "Deadman Tutor"
      )
    ).flatMap((kind, icons) => icons.map(_.toLowerCase -> kind)).toMap

  /** Icons that say nothing about what's sold, or whose shops don't belong with any others */
  private val unhelpfulIcons =
    Set(
      "bank",
      "quest start",
      "holiday item trader",
      "estate agent",
      "makeover mage",
      "newspaper trader",
      "candle shop",
      "rope trader"
    )

  /** Shops whose icon is missing or misleads */
  private val byPage: Map[String, String] =
    List(
      "Magic" -> List(
        "Baba Yaga's Magic Shop.",
        "Battle Runes",
        "Lundail's Arena-side Rune Shop.",
        "Mage Arena Staffs.",
        "Magic Guild Store (Mystic Robes)"
      ),
      archery -> List(
        "Aaron's Archery Appendages.",
        "Authentic Throwing Weapons.",
        "Dargaud's Bow and Arrows.",
        "Ava's Odds and Ends",
        "Leon's Prototype Crossbow.",
        "Hirko",
        "Ak-Haranu's Exotic Shop."
      ),
      armour -> List(
        "White Knight Armoury",
        "Initiate Temple Knight Armoury",
        "Proselyte Temple Knight Armoury",
        "Scavvo's Rune Store.",
        "Oziach (shop)",
        "Valaine's Shop of Champions.",
        "Reldak's Leather Armour"
      ),
      melee -> List("Weapons galore", "Tamayu's Spear Stall", "Happy Heroes' H'emporium.", "Smith"),
      "Mining" -> List("Ore store", "Ore seller."),
      "Fishing" -> List("Keepa Kettilon's store", "Tiadeche's Karambwan Stall"),
      "Food and cooking" -> List("Rok's Chocs Box.", "Culinaromancer's Chest", "Gnome Waiter", "Ali the Kebab seller"),
      "Pubs" -> List("Barmaid", "Raqueel", "Bartender (The Warrens)"),
      "General stores" -> List(
        "Trader Stan's Trading Post",
        "Sigmund the Merchant (shop)",
        "Shantay Pass Shop",
        "Neitiznot supplies.",
        "Legends Guild General Store."
      ),
      "Farming" -> List("Chet", "Gardener Gunnhild"),
      "Crafting" -> List("Miltog's Lamps", "Darkmeyer Lantern Shop"),
      "Building" -> List("Seb's Shipyard Supplies"),
      "Clothes, silk, and fur" -> List("Trader Sven's Black-market Goods.", "Silk trader", "Contraband yak produce."),
      "Rewards" -> List("Alry the Angler's Angling Accessories", "Mixology Rewards")
    ).flatMap((kind, pages) => pages.map(_ -> kind)).toMap

  /** Shops to find under another kind as well as their usual one. Woodcutting has no icon of its own. */
  private val alsoUnder: Map[String, String] =
    List(
      "Woodcutting" -> List("Perry's Chop-chop Shop", "Bob's Brilliant Axes", "Lunami's Axe Shop", "Forestry Shop"),
      "Mining" -> List("TzHaar-Hur-Lek's Ore and Gem Store", "TzHaar-Hur-Rin's Ore and Gem Store")
    ).flatMap((kind, pages) => pages.map(_ -> kind)).toMap

  /** @param isGardener whether the wiki lists the page as one of the gardeners who look after crops */
  def of(page: String, details: Option[ShopPage], isGardener: Boolean, stock: Stock): List[String] = {
    val extra = alsoUnder.get(page.stripSuffix("."))
    val main =
      byPage.get(page)
        .orElse(details.flatMap(_.icon).flatMap(icon => byIcon.get(icon.toLowerCase)))
        .orElse(Option.when(isGardener)("Farming"))
        .orElse(capes(stock))
        .orElse(Option.when(!stock.takesCoins && stock.takesAnything && extra.isEmpty)("Rewards"))

    val equipment = main.toList.filter(Set(melee, archery, armour).contains).flatMap(_ => bySales(stock))
    (extra.toList ++ main ++ equipment).distinct
  }

  /** Whether an icon isn't one that this knows what to do with */
  def isUnknown(icon: String): Boolean =
    !byIcon.contains(icon.toLowerCase) && !unhelpfulIcons.contains(icon.toLowerCase) && !icon.equalsIgnoreCase("Forestry shop")

  private def capes(stock: Stock): Option[String] = {
    val names = stock.displayNames.map(_.toLowerCase)
    if (names.isEmpty)
      None
    else if (names.forall(_.matches("team-\\d+ cape")))
      Some("Team capes")
    else if (names.forall(_.matches(".* (cape|hood)( ?\\(t\\))?")))
      Some("Skill capes")
    else
      None
  }

  /** Each sort of equipment that's at least a fifth of what the shop sells, as an icon of a sword can
    * be for a shop that sells as many bows */
  private def bySales(stock: Stock): List[String] = {
    val sorts = stock.equipment.flatMap(sortOf)
    List(melee, archery, armour).filter(sort => sorts.count(_ == sort) * 5 >= stock.displayNames.size.max(1))
  }

  private def sortOf(equipment: Equipment): Option[String] = {
    val style = equipment.combatStyle.getOrElse("")
    equipment.slot match {
      case "ammo" => Some(archery)
      case "weapon" | "2h" =>
        if (Set("bow", "crossbow", "thrown", "chinchompas").contains(style)) Some(archery)
        else if (style.contains("staff") || style.contains("wand")) None
        else Some(melee)
      case "head" | "body" | "legs" | "shield" | "hands" | "feet" => Some(armour)
      case _ => None
    }
  }
}
