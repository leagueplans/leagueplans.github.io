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
    * @param rangedBonus how much it adds to ranged accuracy, which can be negative
    * @param magicBonus how much it adds to magic accuracy, which can be negative
    */
  final case class Equipment(item: String, slot: String, combatStyle: Option[String], rangedBonus: Int, magicBonus: Int)

  object Equipment {
    /** The columns that a query has to select */
    val columns: List[String] = 
      List("page_name_sub", "equipment_slot", "combat_style", "range_attack_bonus", "magic_attack_bonus")

    given Decoder[Equipment] =
      (c: HCursor) =>
        for {
          item <- c.get[String]("page_name_sub")
          slot <- c.get[Option[String]]("equipment_slot")
          style <- c.get[Option[String]]("combat_style")
          ranged <- c.get[Option[Int]]("range_attack_bonus")
          magic <- c.get[Option[Int]]("magic_attack_bonus")
        } yield Equipment(
          item,
          slot.getOrElse("").toLowerCase,
          style.map(_.toLowerCase),
          ranged.getOrElse(0),
          magic.getOrElse(0)
        )
  }

  /** What a shop sells, as far as its kind goes
    *
    * @param recognised how many of the things it sells are known items, whether or not they're equipment
    */
  final case class Stock(
    displayNames: List[String],
    recognised: Int,
    equipment: List[Equipment],
    takesCoins: Boolean,
    takesAnything: Boolean
  )

  private val melee = "Melee weapons"
  private val archery = "Archery"
  private val armour = "Armour"
  private val magic = "Magic"
  private val clothes = "Clothes, silk, and fur"

  private val byIcon: Map[String, String] =
    List(
      "General stores" -> List("General store"),
      "Pubs" -> List("Pub"),
      "Food and cooking" ->
        List("Food shop", "Cookery shop", "Spice shop", "Vegetable shop", "Kebab shop", "Tea trader", "Wine trader", "Cooking range"),
      "Fishing" -> List("Fishing shop"),
      melee -> List("Sword shop", "Axe shop", "Scimitar shop", "Mace shop"),
      archery -> List("Archery shop"),
      magic -> List("Magic shop", "Staff shop"),
      armour ->
        List("Platebody shop", "Shield shop", "Helmet shop", "Platelegs shop", "Chainbody shop", "Plateskirt shop"),
      clothes -> List("Clothes shop", "Fur trader", "Silk trader", "Dye trader"),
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

  /** Shops of these kinds go under each of them that something they sell is for, as an icon of a sword
    * can be for a shop that sells bows too */
  private val combat = List(melee, archery, magic, armour)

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

  /** Shops that can't be told from their icon or stock, or whose icon misleads */
  private val byPage: Map[String, String] =
    List(
      archery -> List("Ava's Odds and Ends", "Hirko"),
      "Mining" -> List("Ore store", "Ore seller."),
      "Fishing" -> List("Tiadeche's Karambwan Stall"),
      "Food and cooking" -> List(
        "Rok's Chocs Box.",
        "Culinaromancer's Chest",
        "Gnome Waiter",
        "Ali the Kebab seller",
        "Keepa Kettilon's store"
      ),
      "Pubs" -> List("Barmaid", "Raqueel", "Bartender (The Warrens)"),
      "General stores" -> List(
        "Trader Stan's Trading Post",
        "Sigmund the Merchant (shop)",
        "Shantay Pass Shop",
        "Neitiznot supplies.",
        "Legends Guild General Store."
      ),
      "Farming" -> List("Gardener Gunnhild", "Malignius Mortifer"),
      "Crafting" -> List("Miltog's Lamps", "Darkmeyer Lantern Shop"),
      "Building" -> List("Seb's Shipyard Supplies"),
      clothes -> List("Trader Sven's Black-market Goods.", "Silk trader", "Contraband yak produce."),
      "Rewards" -> List("Mixology Rewards")
    ).flatMap((kind, pages) => pages.map(_ -> kind)).toMap

  /** Shops to find under another kind as well as their usual one. Woodcutting has no icon of its own. */
  private val alsoUnder: Map[String, String] =
    List(
      "Woodcutting" -> List("Perry's Chop-chop Shop", "Bob's Brilliant Axes", "Lunami's Axe Shop", "Forestry Shop"),
      "Mining" -> List("TzHaar-Hur-Lek's Ore and Gem Store", "TzHaar-Hur-Rin's Ore and Gem Store"),
      // These mostly sell raw fish
      "Food and cooking" -> List(
        "Flosi's Fishmongers",
        "Port Roberts Fish Stall",
        "Tiadeche's Karambwan Stall",
        "Two Feet Charley's Fish Shop"
      ),
      clothes -> List("Malignius Mortifer")
    ).flatMap((kind, pages) => pages.map(_ -> kind)).toMap

  /** Shops that sell mostly weapons or armour, but not for fighting with */
  private val notForCombat =
    Set("Diango", "Flower Girl")

  /** Shops where what's worn is clothing rather than armour */
  private val sellsClothes = Set("Ali's Discount Wares.")

  /** @param isGardener whether the wiki lists the page as one of the gardeners who look after crops */
  def of(page: String, details: Option[ShopPage], isGardener: Boolean, stock: Stock): List[String] = {
    val extra = alsoUnder.get(page.stripSuffix("."))
    val main =
      byPage.get(page)
        .orElse(details.flatMap(_.icon).flatMap(icon => byIcon.get(icon.toLowerCase)))
        .orElse(Option.when(isGardener)("Farming"))
        .orElse(capes(stock))
        .orElse(Option.when(isMostlyRunes(stock))(magic))
        .orElse(Option.when(!stock.takesCoins && stock.takesAnything && extra.isEmpty)("Rewards"))

    val known = extra.toList ++ main
    if (main.exists(combat.contains))
      (known ++ sortsOf(stock)).distinct
    else if (known.isEmpty && isMostlyEquipment(stock) && !notForCombat.contains(page))
      sortsOf(stock).map(sort => if (sort == armour && sellsClothes.contains(page)) clothes else sort)
    else
      known.distinct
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

  private def isMostlyRunes(stock: Stock): Boolean =
    stock.displayNames.count(_.toLowerCase.matches(".* rune( pack)?")) * 2 > stock.displayNames.size

  private def isMostlyEquipment(stock: Stock): Boolean =
    stock.equipment.count(sortsOf(_).nonEmpty) * 2 > stock.recognised

  private def sortsOf(stock: Stock): List[String] =
    combat.filter(stock.equipment.flatMap(sortsOf).contains)

  private def sortsOf(equipment: Equipment): List[String] = {
    val style = equipment.combatStyle.getOrElse("")
    equipment.slot match {
      // For knocking people out, to pick their pockets
      case _ if equipment.item.toLowerCase.contains("blackjack") => List.empty
      case "ammo" => List(archery)
      case "weapon" | "2h" =>
        if (Set("bow", "crossbow", "thrown", "chinchompas").contains(style)) List(archery)
        else if (style.contains("staff") || style.contains("wand")) List(magic)
        // Something that's held, but not to fight with, such as a talisman
        else if (style.isEmpty || style == "unarmed") List.empty
        else List(melee)
      case "head" | "body" | "legs" | "shield" | "hands" | "feet" =>
        armour ::
          Option.when(equipment.rangedBonus > 0)(archery).toList :::
          Option.when(equipment.magicBonus > 0)(magic).toList
      case _ => List.empty
    }
  }
}
