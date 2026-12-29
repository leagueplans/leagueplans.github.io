package com.leagueplans.ui.model.plan.merge

import com.leagueplans.ui.model.plan.{Effect, EffectList, ItemChange, ItemQuantity}
import com.leagueplans.ui.model.plan.Effect.{AddItem, BuyBankSpace, BuyFromShop, DepositAll, MoveItem, SetBankPin}
import com.leagueplans.ui.model.plan.merge.MergeRules.Merged
import com.leagueplans.ui.model.player.Player
import com.leagueplans.ui.model.player.item.{ItemEffects, ItemRules}

/** Keeps a step's effects merged, so that a step reads as what it does rather than every click
  * that made it. `MergeRules` says which pairs of effects make a single change, and an effect only
  * merges with an earlier one if it can move back next to it without changing what the step does,
  * which `EffectDependencies` decides.
  *
  * Whatever a merge leaves that comes to nothing at the step is dropped too: unequipping everything
  * just after equipping it, say, leaves a move of everything that's equipped, which is nothing if
  * nothing was equipped when the step started. That needs the player before the step, so nothing
  * is dropped without it.
  */
object StepEffects {
  /** Adds an effect to the end of a step's effects, merging it where it can. Between an exact
    * amount and the most, the later choice replaces the earlier.
    *
    * @param playerAtStart the player before the step's effects apply, if it's known
    * @param rules what effects do to items, which tells whether an item can fill a place, and what a
    *              purchase costs
    */
  def add(effects: EffectList, effect: Effect, playerAtStart: Option[Player], rules: ItemRules): EffectList =
    withoutMergedNoOps(
      insert(unmerged(effects), Entry(effect, merged = false), rules, keepLatestChoice = true, playerAtStart),
      playerAtStart,
      rules
    )

  /** Merges a step's effects again, as after deleting, reordering or editing one. Only merges that
    * leave the step's result alone are made, apart from adding up purchases of the same thing, which
    * can change what they cost. Keeping the later choice between an exact amount and the most is for
    * when an effect is added, and would otherwise replace effects nobody touched.
    *
    * @param playerAtStart the player before the step's effects apply, if it's known
    */
  def reconcile(effects: EffectList, playerAtStart: Option[Player], rules: ItemRules): EffectList =
    withoutMergedNoOps(
      effects.underlying.foldLeft(List.empty[Entry])((entries, effect) =>
        insert(entries, Entry(effect, merged = false), rules, keepLatestChoice = false, playerAtStart)
      ),
      playerAtStart,
      rules
    )

  /** As `add`, without dropping anything. Tests turn off keeping the later choice to check that
    * every other merge leaves the step's result alone. */
  private[merge] def merged(
    effects: EffectList,
    effect: Effect,
    rules: ItemRules,
    keepLatestChoice: Boolean,
    playerAtStart: Option[Player]
  ): EffectList =
    EffectList(insert(unmerged(effects), Entry(effect, merged = false), rules, keepLatestChoice, playerAtStart).map(_.effect))

  /** An effect, and whether it came from merging others */
  private final case class Entry(effect: Effect, merged: Boolean)

  private def unmerged(effects: EffectList): List[Entry] =
    effects.underlying.map(Entry(_, merged = false))

  /** Adds an entry to the end of the others, merging it with the nearest earlier effect it can,
    * looking back only as far as the new effect could move without changing the step's result */
  private def insert(
    entries: List[Entry],
    entry: Entry,
    rules: ItemRules,
    keepLatestChoice: Boolean,
    playerAtStart: Option[Player]
  ): List[Entry] = {
    val effects = entries.map(_.effect)
    def canReach(i: Int): Boolean =
      effects.drop(i + 1).forall(EffectDependencies.canMoveBefore(entry.effect, _, rules))
    // The player where each effect applies
    lazy val players = playerAtStart.map(start => effects.scanLeft(start)(applyIfItem(_, _, rules)).toVector)
    def again(entries: List[Entry], entry: Entry) = insert(entries, entry, rules, keepLatestChoice, playerAtStart)

    effects.zipWithIndex.reverse
      .takeWhile((_, i) => canReach(i))
      .collectFirst(Function.unlift((existing, i) =>
        MergeRules.merge(existing, entry.effect, rules.items, keepLatestChoice, players.map(_(i))).map((_, i))
      ))
      match {
        case None =>
          entries :+ entry
        // The new effect stays at the end if the earlier one could move forward to meet it. It may
        // have freed space that what came between needed, say.
        case Some((Merged.Later, i)) if effects.drop(i + 1).forall(EffectDependencies.canMoveBefore(_, effects(i), rules)) =>
          // The new effect may stand in for more of the earlier effects
          again(entries.patch(i, Nil, 1), entry.copy(merged = true))
        case Some((Merged.Later, i)) =>
          again(entries.take(i), entry.copy(merged = true)) ++ entries.drop(i + 1)
        case Some((Merged.Into(merged), i)) =>
          // What's merged takes the earlier effect's place, where it may merge again. An earlier
          // effect that stands unchanged keeps its own mark.
          val mergedEntries = merged.map(effect => Entry(effect, merged = effect != effects(i) || entries(i).merged))
          mergedEntries.foldLeft(entries.take(i))(again) ++ entries.drop(i + 1)
      }
  }

  /** Drops the effects that came from merging and come to nothing where they apply */
  private def withoutMergedNoOps(entries: List[Entry], playerAtStart: Option[Player], rules: ItemRules): EffectList =
    playerAtStart match {
      case None =>
        EffectList(entries.map(_.effect))
      case Some(start) =>
        val (_, kept) = entries.foldLeft((start, List.empty[Effect])) { case ((player, kept), entry) =>
          val keep = !entry.merged || !comesToNothing(entry.effect, player, rules)
          (applyIfItem(player, entry.effect, rules), if (keep) kept :+ entry.effect else kept)
        }
        EffectList(kept)
    }

  /** Whether an effect that's worked out where it applies changes nothing */
  private def comesToNothing(effect: Effect, player: Player, rules: ItemRules): Boolean =
    effect match {
      case e @ AddItem(_, ItemChange.Fill | ItemChange.Empty, _, _) => ItemEffects.count(e, player, rules.items) == 0
      case e @ MoveItem(_, ItemQuantity.Max, _, _, _, _) => ItemEffects.count(e, player, rules.items) == 0
      case DepositAll(source) => ItemEffects.deposits(source, player, rules.items).isEmpty
      case _ => false
    }

  private def applyIfItem(player: Player, effect: Effect, rules: ItemRules): Player =
    effect match {
      case e: (AddItem | MoveItem | DepositAll | SetBankPin.type | BuyBankSpace | BuyFromShop) => rules(player, e)
      case _ => player
    }
}
