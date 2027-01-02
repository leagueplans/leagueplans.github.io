package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.Shop
import com.leagueplans.ui.dom.planning.player.card.Card
import com.leagueplans.ui.model.player.shop.ShopPage
import com.leagueplans.uicommon.dom.Tooltip
import com.leagueplans.uicommon.dom.form.Select
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, StringSeqValueMapper, eventPropToProcessor, seqToModifier, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Chooses which of a shop's stock tables to show, as rows of the shop's facts. The app can't tell
  * which one the player has, so they always choose. */
object StockChoice {
  /** One that depends on two things: which goods to see, and the player's progress */
  final case class Tier(goods: String, progress: String, table: Shop.ID)

  private val mostButtons = 3
  private val question = "Which should I choose?"
  private val explanation =
    "This shop's stock or prices depend on your progress, or on what you're wearing. Choose what will " +
      "apply at this step, as the app doesn't work that out from your plan."

  /** Labels for stalls that share a wiki page, rather than for what the player has done */
  private val stalls = Set("east", "west")

  def apply(page: ShopPage, stock: Signal[Option[Shop]], ctx: ShopContext): List[L.HtmlElement] = {
    def choose(id: Shop.ID): Unit = ctx.navigation.chooseStock(page, id)
    val explained = Var(false)
    val rows = tiers(page) match {
      case Some(tiers) => byProgress(tiers, stock.map(_.map(_.id)), choose, explained, ctx.tooltip)
      case None => ShopElement.fact("Stock", one(page, stock.map(_.map(_.id)), choose, explained, ctx.tooltip))
    }
    rows ++ Option.when(dependsOnPlayer(page))(L.dd(
      L.cls(Styles.explanation),
      L.display <-- explained.signal.map(if (_) "" else "none"),
      explanation
    ))
  }

  def whatToChoose(page: ShopPage): String =
    if (dependsOnPlayer(page)) "your progress" else "a stall"

  private[shop] def dependsOnPlayer(page: ShopPage): Boolean =
    !page.tables.forall(_.label.exists(stalls.contains))

  private def one(page: ShopPage, chosen: Signal[Option[Shop.ID]], choose: Shop.ID => Unit, explained: Var[Boolean], tooltip: Tooltip): L.Div = {
    val options = page.tables.map(table => table.id -> ShopText.tableLabel(table))
    L.div(
      L.cls(Styles.choice),
      if (options.sizeIs <= mostButtons)
        buttons(options, chosen, choose, "Stock")
      else
        menu(options, chosen, choose, "Stock"),
      L.when(dependsOnPlayer(page))(ExplainButton(question, explained, tooltip))
    )
  }

  private def byProgress(tiers: List[Tier], chosen: Signal[Option[Shop.ID]], choose: Shop.ID => Unit, explained: Var[Boolean], tooltip: Tooltip): List[L.HtmlElement] = {
    val goods = tiers.map(_.goods).distinct
    val pickedGoods = Var(goods.head)
    val chosenTier = chosen.map(id => tiers.find(tier => id.contains(tier.table)))
    val shownGoods = Signal.combine(chosenTier, pickedGoods.signal).map((tier, picked) => tier.fold(picked)(_.goods))

    val goodsRow = L.div(
      L.cls(Styles.choice),
      L.span(
        L.cls(ShopStyles.segments),
        L.role("group"),
        L.aria.label("Stock"),
        goods.map(option =>
          segment(option, shownGoods.map(_ == option)).amend(
            L.onClick.compose(_.sample(chosenTier)) --> { tier =>
              pickedGoods.set(option)
              // The same progress, for the other goods
              tier.flatMap(tier => tiers.find(other => other.goods == option && other.progress == tier.progress))
                .foreach(other => choose(other.table))
            }
          )
        )
      )
    )
    val progressRow = L.div(
      L.cls(Styles.choice),
      L.child <-- shownGoods.distinct.map(goods =>
        menu(tiers.filter(_.goods == goods).map(tier => tier.table -> tier.progress), chosen, choose, "Progress")
      ),
      ExplainButton(question, explained, tooltip)
    )
    ShopElement.fact("Stock", goodsRow) ++ ShopElement.fact("Progress", progressRow)
  }

  private def buttons(options: List[(Shop.ID, String)], chosen: Signal[Option[Shop.ID]], choose: Shop.ID => Unit, name: String): L.Span =
    L.span(
      L.cls(ShopStyles.segments),
      L.role("group"),
      L.aria.label(name),
      options.map((id, label) =>
        segment(label, chosen.map(_.contains(id))).amend(L.onClick --> (_ => choose(id)))
      )
    )

  private def segment(label: String, pressed: Signal[Boolean]): L.Button =
    L.button(L.cls(Card.Styles.segment, ShopStyles.segment), L.tpe("button"), label, L.aria.pressed <-- pressed.map(_.toString))

  private def menu(options: List[(Shop.ID, String)], chosen: Signal[Option[Shop.ID]], choose: Shop.ID => Unit, name: String): L.Div = {
    val all = options.map((id, label) => Select.Opt(Option(id), label))
    Select.dropdown[Option[Shop.ID]](
      chosen.map(chosen =>
        List(Select.Group(None, if (chosen.isEmpty) Select.Opt(None, "Choose…") :: all else all))
      ),
      chosen,
      Observer(_.foreach(choose)),
      ariaLabel = Some(name)
    )
  }

  private val subquests = """(food, )?(\d+) Subquests?""".r
  private val completed = """(food, )?full(, diary)?""".r

  /** The Culinaromancer's Chest's stock grows with each part of Recipe for Disaster, separately for
    * its food and its equipment, which the wiki has as 22 tables */
  private[shop] def tiers(page: ShopPage): Option[List[Tier]] = {
    val tiers = page.tables.flatMap(table =>
      table.label.collect {
        case subquests(food, count) =>
          val progress = count.toInt match {
            case 0 => "No sub-quests done"
            case 1 => "1 sub-quest done"
            case n => s"$n sub-quests done"
          }
          Tier(goodsOf(food), progress, table.id)
        case completed(food, diary) =>
          Tier(goodsOf(food), if (diary == null) "Recipe for Disaster complete" else "Complete, with the elite diary", table.id)
      }
    )
    Option.when(tiers.nonEmpty && tiers.size == page.tables.size)(tiers.sortBy(_.goods != "Food"))
  }

  private def goodsOf(food: String): String =
    if (food == null) "Equipment" else "Food"

  @js.native @JSImport("/styles/planning/player/shop/stockChoice.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val explanation: String = js.native
    val choice: String = js.native
  }
}
