package com.leagueplans.scraper.dumper.shops

import cats.data.NonEmptyList
import com.leagueplans.common.model.ShopLine.{Cost, Offer, Pricing}
import com.leagueplans.common.model.ShopOverrides.{OnPage, PlaceRegion}
import com.leagueplans.common.model.{AcceptedItems, GameMap, InfoboxKey, Item, ItemData, ScrapedShop, Shop, ShopCurrency, ShopLine, ShopMode, ShopOverrides, ShopScrape}
import com.leagueplans.scraper.dumper.shops.ItemMatcher.Infobox
import com.leagueplans.scraper.maps.MapSheets
import com.leagueplans.scraper.wiki.model.StorelineRow.Stock
import com.leagueplans.scraper.wiki.model.{MapPin, ResolvedTitle, ShopPage, ShopTrade, StorelineRow}
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopAssemblerTest extends AnyFreeSpec with Matchers {
  private def item(id: Int, name: String, versions: String*): (InfoboxKey, Item.ID, ItemData) =
    (
      InfoboxKey(pageID = name.hashCode, versions.toList),
      Item.ID(id),
      ItemData(
        gameID = Some(id * 100),
        name,
        examine = "",
        NonEmptyList.one(ItemData.Image(Item.Image.Bin(1), "png", "", "")),
        Item.Bankable.Yes(stacks = true),
        stackable = false,
        noteable = true,
        equipmentType = None
      )
    )

  private val coins = ShopCurrency.OfItem(Item.ID(1))

  private val matcher = {
    val pages = List("Coins", "Knife", "Prayer potion", "Bark", "Rod")
    ItemMatcher(
      pages.map(title => title -> ResolvedTitle(title, Some(title.hashCode), None)).toMap +
        ("Prayer potion(3)" -> ResolvedTitle("Prayer potion", Some("Prayer potion".hashCode), Some("3 dose"))),
      List(
        Infobox("Coins", "Coins", None, isDefault = true, Some(1), Set(100)),
        Infobox("Knife", "Knife", None, isDefault = true, Some(6), Set(200)),
        Infobox("Prayer potion", "Prayer potion#(3)", Some("3 dose"), isDefault = false, Some(114), Set(300)),
        Infobox("Prayer potion", "Prayer potion#(4)", Some("4 dose"), isDefault = true, Some(152), Set(400)),
        Infobox("Prayer potion", "Prayer potion", Some("Beta"), isDefault = false, Some(1), Set(999)),
        Infobox("Bark", "Bark", None, isDefault = true, Some(1), Set(500)),
        Infobox("Rod", "Rod", None, isDefault = true, Some(10), Set(600))
      ),
      AcceptedItems(
        nextID = 7,
        Vector(
          item(1, "Coins"),
          item(2, "Knife"),
          item(3, "Prayer potion", "3 dose"),
          item(4, "Prayer potion", "4 dose"),
          item(5, "Bark"),
          item(6, "Rod")
        ),
        retired = Map.empty
      )
    )
  }

  private val knife =
    StorelineRow(
      page = "General Store",
      item = "Knife",
      displayName = "Knife",
      label = None,
      price = Some(7),
      currency = "Coins",
      markup = 1300,
      rise = 30,
      Stock.Limited(5),
      restockTicks = Some(100),
      places = List(("[[Lumbridge]]", "Misthalin")),
      shopVersions = List.empty
    )

  private val rod = knife.copy(item = "Rod", displayName = "Rod", price = Some(13))

  private val details =
    ShopAssembler.Details(
      pageIDs = Map("General Store" -> 10),
      pages = Map("General Store" -> ShopPage(Some("General store"), Vector(pin(3214, 3246)))),
      gardeners = Set.empty,
      equipment = Map.empty,
      trades = Map.empty
    )

  private def pin(
    x: Int,
    y: Int,
    mapID: Option[Int] = None,
    shopVersion: Option[String] = None,
    place: Option[String] = None
  ): ShopPage.Pin =
    ShopPage.Pin(MapPin(x, y, plane = 0, zoom = None, mapID), shopVersion, place)

  private val sheets =
    MapSheets(List(GameMap(
      26,
      "Wilderness Dungeons",
      surface = false,
      GameMap.Point(26, 0, 0, 0),
      squares = List(GameMap.Piece(2496, 4672, 0, 1, 3072, 10304)),
      zones = List.empty
    )))

  private def assemble(rows: StorelineRow*): ShopScrape =
    assembleWith(details, rows*)

  private def assembleWith(details: ShopAssembler.Details, rows: StorelineRow*): ShopScrape =
    ShopAssembler.assemble(rows.toList, details, matcher, ShopOverrides.empty, sheets)

  private def fixed(offers: (Int, List[Cost])*): Pricing =
    Pricing.Fixed(NonEmptyList.fromListUnsafe(offers.toList.map(Offer(_, _))))

  private def onlyLine(rows: StorelineRow*): ShopLine =
    assemble(rows*).shops.flatMap(_.lines) match {
      case Vector(line) => line
      case others => fail(s"Expected one line, not $others")
    }

  "ShopAssembler" - {
    "assembling a shop" in {
      assemble(knife) shouldBe ShopScrape(
        Vector(ScrapedShop(
          pageID = 10,
          name = "General Store",
          label = None,
          List("General stores"),
          List(Shop.Location("Lumbridge", Some("Misthalin"), Some(Shop.Point(3214, 3246, 0)))),
          omittedTrades = 0,
          Vector(ShopLine(
            Item.ID(2),
            Pricing.Rising(coins, value = 6, markup = 1300, rise = 30),
            Some(5),
            Some(100),
            Set.empty,
            label = None
          ))
        )),
        findings = List.empty
      )
    }

    "leaves out what a shop only buys" in {
      assemble(knife.copy(price = None)).shops shouldBe empty
      assemble(knife.copy(stock = Stock.Limited(0))).shops shouldBe empty
    }

    "matching items" - {
      def itemFor(name: String): Item.ID = onlyLine(knife.copy(item = name)).item

      "takes the version that a redirect leads to" in {
        itemFor("Prayer potion(3)") shouldBe Item.ID(3)
      }

      "takes the version that's named after a #, however it's worded" in {
        itemFor("Prayer potion#3 dose") shouldBe Item.ID(3)
        itemFor("Prayer potion#(3)") shouldBe Item.ID(3)
      }

      "takes the page's default version if none is named" in {
        itemFor("Prayer potion") shouldBe Item.ID(4)
      }

      "reports a version that isn't one of our items" in {
        val scrape = assemble(knife.copy(item = "Prayer potion#Beta"))
        scrape.shops shouldBe empty
        scrape.findings.flatMap(_.entries) shouldBe List("Knife (General Store)")
      }
    }

    "prices" - {
      "never change if they were set by hand, which is reported" in {
        val scrape = assemble(knife.copy(price = Some(9)))
        scrape.shops.flatMap(_.lines).map(_.pricing) shouldBe Vector(fixed(1 -> List(Cost(coins, 9))))
        scrape.findings.flatMap(_.entries) shouldBe List("Knife (General Store): 9, where the item's value gives 7")
      }

      "never change if the stock is unlimited" in {
        val line = onlyLine(knife.copy(stock = Stock.Unlimited))
        line.pricing shouldBe fixed(1 -> List(Cost(coins, 7)))
        line.stock shouldBe None
      }

      "are for a whole bundle" in {
        def size(name: String): Pricing = onlyLine(knife.copy(displayName = name, stock = Stock.Unlimited)).pricing
        size("Knife (x1,000)") shouldBe fixed(1000 -> List(Cost(coins, 7)))
        size("2 × Knife") shouldBe fixed(2 -> List(Cost(coins, 7)))
      }

      "are nothing for something free" in {
        onlyLine(knife.copy(price = Some(0), stock = Stock.Unlimited)).pricing shouldBe fixed(1 -> List.empty)
        onlyLine(knife.copy(currency = "None", stock = Stock.Unlimited)).pricing shouldBe fixed(1 -> List.empty)
      }

      "are in points if the currency isn't an item, whose names are the same however they're capitalised" in {
        val slayer = knife.copy(currency = "Points", stock = Stock.Unlimited)
        val shop = assemble(slayer, slayer.copy(item = "Bark"), slayer.copy(item = "Rod", currency = "points")).shops.head
        shop.lines.map(_.pricing).distinct shouldBe Vector(fixed(1 -> List(Cost(ShopCurrency.Points("Points"), 7))))
      }

      "keep each way to buy the same item" in {
        val single = knife.copy(stock = Stock.Unlimited)
        onlyLine(single, single.copy(displayName = "2 × Knife", price = Some(10))).pricing shouldBe
          fixed(1 -> List(Cost(coins, 7)), 2 -> List(Cost(coins, 10)))
      }
    }

    "trades from the wiki's recipes" - {
      val sold = knife.copy(currency = "Bark", price = Some(50), stock = Stock.Unlimited)
      val trade = ShopTrade(List("General Store"), "Knife", Some(1), List("Bark" -> Some(50), "Rod" -> Some(3)))

      def test(row: StorelineRow, trades: ShopTrade*)(price: List[Cost], omittedTrades: Int): Assertion = {
        val shop = assembleWith(details.copy(trades = Map("General Store" -> trades.toList)), row).shops.head
        shop.lines.map(_.pricing) shouldBe Vector(fixed(1 -> price))
        shop.omittedTrades shouldBe omittedTrades
      }

      val bark = ShopCurrency.OfItem(Item.ID(5))
      val rod = ShopCurrency.OfItem(Item.ID(6))

      "give the whole price, if the shop's is part of it" in
        test(sold, trade)(List(Cost(bark, 50), Cost(rod, 3)), omittedTrades = 0)

      "are left out and counted if they're another way to get the item" in
        test(sold, trade.copy(materials = List("Bark" -> Some(49), "Rod" -> Some(3))))(List(Cost(bark, 50)), 1)

      "are left out and counted if they make something else, or another amount" in
        test(sold, trade.copy(item = "Coins"), trade.copy(quantity = Some(3)))(List(Cost(bark, 50)), 2)

      "aren't counted if they're the price that the shop already gives" in
        test(sold, trade.copy(materials = List("Bark" -> Some(50))))(List(Cost(bark, 50)), 0)
    }

    "takes a price without a stock number as unlimited, and reports it" in {
      val scrape = assemble(knife.copy(stock = Stock.Unstated))
      scrape.shops.flatMap(_.lines).map(_.stock) shouldBe Vector(None)
      scrape.findings.flatMap(_.entries) shouldBe List("Knife (General Store)")
    }

    "lists an item once if it's sold in several places" in {
      val inVarrock = knife.copy(places = List(("[[Varrock]]", "Misthalin")), shopVersions = List("(2)"))
      val shop = assemble(knife.copy(shopVersions = List("(1)")), inVarrock).shops.head
      shop.lines should have size 1
      shop.locations.map(_.name) shouldBe List("Lumbridge", "Varrock")
    }

    "labelled stock tables" - {
      "are shops of their own if they share an item with the main one" in {
        val gloves = knife.copy(label = Some("Karamja gloves"), price = Some(6), markup = 1000)
        // Labels are the same whatever their case or punctuation
        val more = rod.copy(label = Some("karamja gloves."))
        assemble(knife, gloves, more).shops.map(shop => (shop.label, shop.lines.map(_.item))) shouldBe Vector(
          (None, Vector(Item.ID(2))),
          (Some("Karamja gloves"), Vector(Item.ID(2), Item.ID(6)))
        )
      }

      "are shops of their own if there's no main one" in {
        assemble(knife.copy(label = Some("east")), rod.copy(label = Some("west"))).shops.map(_.label) shouldBe
          Vector(Some("east"), Some("west"))
      }

      "join the main one if they share nothing with it, and keep the label" in {
        val shops = assemble(knife, rod.copy(label = Some("With Barbarian Training"))).shops
        shops.map(_.label) shouldBe Vector(None)
        shops.flatMap(_.lines).map(line => (line.item, line.modes, line.label)) shouldBe Vector(
          (Item.ID(2), Set.empty, None),
          (Item.ID(6), Set.empty, Some("With Barbarian Training"))
        )
      }

      "join the main one if they're for a game mode, even if they share an item with it" in {
        val inLeague = knife.copy(label = Some("Demonic Pacts League"), stock = Stock.Limited(50))
        val inLeagueToo = inLeague.copy(label = Some("(Raging Echoes League)"))
        val shops = assemble(knife, inLeague, inLeagueToo).shops
        shops.map(_.label) shouldBe Vector(None)
        shops.flatMap(_.lines).map(line => (line.stock, line.modes)) shouldBe Vector(
          (Some(5), Set.empty),
          (Some(50), Set(ShopMode.DemonicPactsLeague, ShopMode.RagingEchoesLeague))
        )
      }
    }

    "map points" - {
      val twoPlaces = knife.copy(places = List(("[[Lumbridge]]", "Misthalin"), ("[[Falador]]", "Asgarnia")))

      def test(row: StorelineRow, pins: ShopPage.Pin*)(points: Option[Shop.Point]*)(findings: String*): Assertion = {
        val pages = Map("General Store" -> ShopPage(Some("General store"), pins.toVector))
        val scrape = assembleWith(details.copy(pages = pages), row)
        scrape.shops.flatMap(_.locations).map(_.point) shouldBe points.toVector
        scrape.findings.flatMap(_.entries) shouldBe findings.toList
      }

      "are paired with places in order" in
        test(twoPlaces, pin(1, 2), pin(3, 4))(Some(Shop.Point(1, 2, 0)), Some(Shop.Point(3, 4, 0)))()

      "are paired with places that the wiki lists as one" in
        test(knife.copy(places = List(("&bull; [[Lumbridge]] <br/> &bull; [[Falador]]", "Misthalin"))), pin(1, 2), pin(3, 4))(
          Some(Shop.Point(1, 2, 0)),
          Some(Shop.Point(3, 4, 0))
        )()

      "are paired with places by name, whatever their order, if every place has one" in {
        val lumbridge = pin(1, 2, place = Some("Lumbridge"))
        val falador = pin(3, 4, place = Some("Falador"))
        val varrock = pin(5, 6, place = Some("Varrock"))
        test(twoPlaces, falador, varrock, lumbridge)(Some(Shop.Point(1, 2, 0)), Some(Shop.Point(3, 4, 0)))()
        test(knife, falador, lumbridge)(Some(Shop.Point(1, 2, 0)))()
        test(twoPlaces, varrock, lumbridge)(Some(Shop.Point(5, 6, 0)), Some(Shop.Point(1, 2, 0)))()
      }

      "are only given to the first place if there are more places than maps" in
        test(twoPlaces, pin(1, 2))(Some(Shop.Point(1, 2, 0)), None)()

      "are reported if there's a different number of places" in
        test(twoPlaces, pin(1, 2), pin(3, 4), pin(5, 6))(Some(Shop.Point(1, 2, 0)), None)("General Store: 2 and 3")

      "aren't reported if every version of the shopkeeper has the same map" in
        test(knife, pin(1, 2), pin(1, 2))(Some(Shop.Point(1, 2, 0)))()

      "are reported if the shopkeeper moves, and the stock doesn't say which version sells it" in
        test(knife, pin(1, 2, shopVersion = Some("(Before)")), pin(3, 4, shopVersion = Some("(After)")))(
          Some(Shop.Point(1, 2, 0))
        )("General Store: 2 maps")

      "are of the version that sells the stock, whatever their order" in {
        val before = pin(1, 2, shopVersion = Some("(Before)"))
        val after = pin(3, 4, shopVersion = Some("(After)"))
        val row = knife.copy(shopVersions = List("(After)"))
        test(row, before, after)(Some(Shop.Point(3, 4, 0)))()
        test(row, after, before)(Some(Shop.Point(3, 4, 0)))()
      }

      "are paired with places in the order that the stock names their versions" in
        test(
          twoPlaces.copy(shopVersions = List("(2)", "(1)")),
          pin(1, 2, shopVersion = Some("(1)")),
          pin(3, 4, shopVersion = Some("(2)"))
        )(Some(Shop.Point(3, 4, 0)), Some(Shop.Point(1, 2, 0)))()

      "are the page's first if it has none for the version that sells the stock" in
        test(knife.copy(shopVersions = List("(After)")), pin(1, 2))(Some(Shop.Point(1, 2, 0)))()

      "are where the shop is in the world, if the wiki's are on one of the game's sheets" in
        test(knife, pin(3084, 10336, mapID = Some(26)))(Some(Shop.Point(2508, 4704, 0)))()

      "are left out and reported if the sheet shows nothing there" in
        test(knife, pin(1, 2, mapID = Some(26)))(None)("General Store: 1, 2 on map 26", "General Store")
    }

    "a place with several regions" - {
      def test(regions: String)(region: String)(findings: ShopScrape.Finding*): Assertion = {
        val scrape = assemble(knife.copy(places = List(("[[Lumbridge]]", regions))))
        scrape.shops.flatMap(_.locations).map(_.region) shouldBe Vector(Some(region))
        scrape.findings shouldBe findings.toList
      }

      "is in the first, without a report, if the others are only needed to use it" in
        test("Asgarnia&Desert, Asgarnia&Fremennik")("Asgarnia")()

      "is reported if it could be in any of them" in
        test("Misthalin,Asgarnia, Kandarin&Desert")("Misthalin")(
          ShopScrape.Finding(
            "Places that the wiki gives several regions, of which the first was used",
            List("Lumbridge (General Store): Misthalin, Asgarnia, Kandarin")
          )
        )
    }

    "overrides" - {
      val used =
        "Overrides, with what they replaced. One is only new here if it was added, or if the wiki has changed what's under it."

      def assembleOver(regions: PlaceRegion*)(shops: OnPage*)(rows: StorelineRow*): ShopScrape =
        ShopAssembler.assemble(rows.toList, details, matcher, ShopOverrides(regions.toList, shops.toList), sheets)

      val store = OnPage("General Store", why = "")

      "replace a place's region, even if the wiki gives one" in {
        val lumbridge = PlaceRegion("Lumbridge", "The sea", why = "")
        val elsewhere = rod.copy(places = List(("[[Lumbridge Castle]]", "Misthalin")))
        val scrape = assembleOver(lumbridge)()(knife, elsewhere)
        scrape.shops.flatMap(_.locations).map(place => (place.name, place.region)) shouldBe
          Vector(("Lumbridge", Some("The sea")), ("Lumbridge Castle", Some("Misthalin")))
        scrape.findings shouldBe List(ShopScrape.Finding(used, List("Lumbridge: The sea instead of Misthalin")))
      }

      "give a region to a place that has none, without reporting that" in
        assembleOver(PlaceRegion("Lumbridge", "The sea", why = ""))()(
          knife.copy(places = List(("[[Lumbridge]]", "No")))
        ).findings.flatMap(_.entries).shouldBe(List("Lumbridge: The sea instead of no region"))

      "replace the kinds of every table on a page, unless one has its own" in {
        val rows = List(knife.copy(label = Some("east")), knife.copy(label = Some("west")))
        val scrape =
          assembleOver()(
            store.copy(kinds = Some(List("Pubs"))),
            store.copy(table = Some("west"), kinds = Some(List.empty))
          )(rows*)
        scrape.shops.map(shop => (shop.label, shop.kinds)) shouldBe
          Vector((Some("east"), List("Pubs")), (Some("west"), List.empty))
        scrape.findings.find(_.title == used).toList.flatMap(_.entries) shouldBe List(
          "General Store (west): no kind instead of General stores",
          "General Store: Pubs instead of General stores"
        )
      }

      "sell other items in place of one, at the same price" in {
        val scrape = assembleOver()(store.copy(items = Map("Cloak" -> List("Rod", "Bark"))))(
          knife,
          knife.copy(item = "Cloak", displayName = "Cloak", price = Some(200), stock = Stock.Unlimited)
        )
        scrape.shops.flatMap(_.lines).map(line => (line.item, line.pricing)).tail shouldBe
          Vector(Item.ID(5), Item.ID(6)).map(_ -> fixed(1 -> List(Cost(coins, 200))))
        scrape.findings.flatMap(_.entries) shouldBe List("Cloak (General Store): Rod, Bark instead of Cloak")
      }

      "leave an item out if there's nothing in its place" in {
        val scrape = assembleOver()(store.copy(items = Map("Rod" -> List.empty)))(knife, rod)
        scrape.shops.flatMap(_.lines).map(_.item) shouldBe Vector(Item.ID(2))
        scrape.findings.flatMap(_.entries) shouldBe List("Rod (General Store): nothing instead of Rod")
      }

      "are reported first if they change nothing" in {
        val scrape =
          assembleOver(PlaceRegion("Lumbridge", "Misthalin", why = ""), PlaceRegion("Varock", "Misthalin", why = ""))(
            store.copy(kinds = Some(List("General stores")), items = Map("Cloak" -> List("Rod"))),
            OnPage("Closed Shop", kinds = Some(List("Pubs")), why = "")
          )(knife.copy(stock = Stock.Unstated))
        scrape.findings.map(_.title) shouldBe
          List(ShopOverrides.unneeded, "Things for sale without a stock number, which were taken as unlimited")
        scrape.findings.head.entries shouldBe List(
          "Cloak (General Store): Rod",
          "Closed Shop: Pubs",
          "General Store: General stores",
          "Lumbridge: Misthalin",
          "Varock: Misthalin"
        )
      }
    }

    "reports a place without a region" in {
      assemble(knife.copy(places = List(("[[Nowhere]]", "No")))).findings shouldBe
        List(ShopScrape.Finding("Places without a region. Add them to overrides.json.", List("Nowhere (General Store)")))
    }
  }
}
