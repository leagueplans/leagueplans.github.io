package com.leagueplans.ui.projection.calculation.validation

import com.leagueplans.common.model.{Item, ShopPricing, Skill}
import com.leagueplans.ui.model.plan.{ExpTarget, ItemChange, Plan}
import com.leagueplans.ui.model.plan.Effect.{AddItem, BuyFromShop, DepositSource, MoveItem}
import com.leagueplans.ui.model.player.item.{BankSpace, Depository, ItemEffects, ItemRoute, UnknownItem}
import com.leagueplans.ui.model.player.mode.GridMaster
import com.leagueplans.ui.model.player.shop.Purchases
import com.leagueplans.ui.model.player.shop.Purchases.Unavailable
import com.leagueplans.ui.model.player.skill.Level
import com.leagueplans.ui.model.player.{Cache, Player}
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas

import scala.math.Ordering.Implicits.infixOrderingOps

sealed trait Validator extends ((Player, Plan.Settings, Cache) => Either[String, Unit])

object Validator {
  /** A place holds no more than it has room for. The message is worded for the effect that
    * filled it, which it's shown with. */
  def depositorySize(kind: Depository.Kind): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        val depository = player.get(kind)
        val spaces = cache.slotsFilled(depository)
        val capacity = player.capacity(kind)
        Either.cond(
          spaces <= capacity,
          right = (),
          left = kind match {
            case slot: Depository.Kind.EquipmentSlot =>
              val contents = depository.contents.toList.sortBy { case ((id, noted), _) => (cache.items(id).fullName, noted) }
              val stacks = contents.forall { case ((id, _), _) => cache.items(id).stackable }
              val named = contents.map { case ((id, noted), n) =>
                val name = itemName(id, noted, cache)
                if (n > 1 && !cache.items(id).stackable) s"${n.withCommas} × $name" else name
              }
              s"This would put ${listed(named)} in the ${place(slot)}, which holds one ${if (stacks) "stack" else "item"}"
            case Depository.Kind.Bank if player.bankSpace != BankSpace.none =>
              s"This would fill ${spaces.withCommas} bank slots, but there are only ${capacity.withCommas} (${player.bankSpace.breakdown})"
            case _ =>
              s"This would fill ${spaces.withCommas} ${place(kind)} slots, but there are only ${capacity.withCommas}"
          }
        )
      }
    }

  /** A bank PIN's space is only unlocked once */
  val bankPinUnset: Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        Either.cond(
          !player.bankSpace.unlocks.contains(BankSpace.Unlock.Pin),
          right = (),
          left = "A bank PIN is already set"
        )
    }

  /** Blocks of bank space are bought in order, each once */
  def nextBankBlock(block: Int): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        val bought = player.bankSpace.blocksBought
        if (BankSpace.price(block).isEmpty) Left(s"There are only ${BankSpace.blockPrices.size} blocks of bank space to buy")
        else if (block <= bought) Left(s"Block $block of bank space is already bought")
        else if (block > bought + 1) Left(s"Block ${bought + 1} of bank space has to be bought before block $block")
        else Right(())
      }
    }

  /** A block of bank space is paid for in full from the inventory or the bank */
  def coinsForBankBlock(block: Int): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        BankSpace.price(block) match {
          case Some(price) if ItemEffects.coinsFor(block, player).isEmpty =>
            def held(kind: Depository.Kind): Long = player.get(kind).count(BankSpace.coins, noted = false).toLong
            val costs = s"Block $block costs ${price.withCommas} coins"
            if (held(Depository.Kind.Inventory) + held(Depository.Kind.Bank) < price) Left(s"$costs, but you can't afford that")
            else Left(s"$costs, and the cost cannot be split between the inventory and the bank")
          case _ => Right(())
        }
    }

  /** The shop sells the item in the plan's game mode. If not, the purchase takes nothing. */
  def soldAt(buy: BuyFromShop, purchases: Purchases): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        val item = cache.items(buy.item).fullName
        purchases.terms(buy.shop, buy.item).map(_ => ()).left.map {
          case Unavailable.NoSuchShop => "This shop is no longer in the game, so the purchase is counted as free"
          case Unavailable.NotSold(shop) => s"${shop.name} doesn't sell $item, so the purchase is counted as free"
          case Unavailable.OtherModes(shop) => s"${shop.name} only sells $item in other game modes, so the purchase is counted as free"
        }
      }
    }

  /** Something sold in bundles can only be bought in whole ones */
  def wholeBundles(buy: BuyFromShop, purchases: Purchases): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        purchases.terms(buy.shop, buy.item).map(line => ShopPricing.smallestBundle(line.pricing)) match {
          case Right(bundle) if buy.quantity % bundle != 0 =>
            val charged = ((buy.quantity - 1) / bundle + 1).toLong * bundle
            Left(
              s"${cache.items(buy.item).fullName} is only sold in lots of ${bundle.withCommas}, " +
                s"so ${buy.quantity.withCommas} will cost as much as ${charged.withCommas}"
            )
          case _ => Right(())
        }
    }

  /** The inventory holds what a purchase costs */
  def affordable(buy: BuyFromShop, purchases: Purchases): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        val short = purchases.shortfall(player, buy)
        Either.cond(
          short.isEmpty,
          right = (),
          left = {
            def amount(item: Item.ID, n: Long): String =
              if (item == BankSpace.coins) s"${n.withCommas} ${if (n == 1) "coin" else "coins"}"
              else s"${n.withCommas} × ${cache.items(item).fullName}"

            // Coins come first
            val costs = purchases.itemCosts(buy).toList.sortBy((item, _) => (item != BankSpace.coins, cache.items(item).fullName))
            val lacking = costs.collect { case (item, _) if short.contains(item) =>
              (item, Purchases.held(player, item))
            }
            val held = lacking.map {
              case (_, 0L) if costs.size == 1 => "none"
              case (_, n) if costs.size == 1 => s"only ${n.withCommas}"
              case (item, 0L) => s"no ${if (item == BankSpace.coins) "coins" else cache.items(item).fullName}"
              case (item, n) => s"only ${amount(item, n)}"
            }
            s"This costs ${listed(costs.map(amount))}, but the inventory has ${listed(held)}"
          }
        )
      }
    }

  /** A place holds enough of an item for an exact removal or move */
  def hasItem(kind: Depository.Kind, itemID: Item.ID, noted: Boolean, requiredCount: Int): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        val heldCount = player.get(kind).count(itemID, noted)
        Either.cond(
          heldCount >= requiredCount,
          right = (),
          left = {
            val name = itemName(itemID, noted, cache)
            val held = if (heldCount == 0) s"no $name" else s"${heldCount.withCommas} × $name"
            val short = if (requiredCount > 1) s", short of ${requiredCount.withCommas}" else ""
            s"The ${place(kind)} has $held at this step$short"
          }
        )
      }
    }

  /** An effect that adds, moves or removes as many as it can must come to at least one item where it
    * applies */
  def allComesToSome(effect: AddItem | MoveItem): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        Either.cond(
          ItemEffects.count(effect, player, cache.items) > 0 || fillsWithUnknown(effect, cache),
          right = (),
          left = {
            def name(item: Item.ID, noted: Boolean) = itemName(item, noted, cache)
            effect match {
              case AddItem(item, ItemChange.Empty, source, noted) =>
                s"The ${place(source)} has no ${name(item, noted)} at this step"
              case AddItem(item, _, target, note) =>
                if (ItemEffects.canFill(cache.items(item), note, target))
                  s"The ${place(target)} has no room for ${name(item, note)} at this step"
                else
                  s"${name(item, note).capitalize} can't be added until full: only unnoted items that each take an inventory slot can"
              case MoveItem(item, _, source, notedInSource, target, noteInTarget) =>
                if (player.get(source).count(item, notedInSource) == 0)
                  s"The ${place(source)} has no ${name(item, notedInSource)} at this step"
                else
                  s"The ${place(target)} has no room for ${name(item, noteInTarget)} at this step"
            }
          }
        )
    }

  /** Whether an unknown item can be added until full depends on whether it stacks, which isn't known */
  private def fillsWithUnknown(effect: AddItem | MoveItem, cache: Cache): Boolean =
    effect match {
      case AddItem(item, ItemChange.Fill, _, _) => UnknownItem.is(cache.items(item))
      case _ => false
    }

  def somethingToDeposit(source: DepositSource): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        Either.cond(
          ItemEffects.deposits(source, player, cache.items).nonEmpty,
          right = (),
          left = source match {
            case DepositSource.Inventory => "The inventory has nothing to bank at this step"
            case DepositSource.Equipment => "Nothing worn can be banked at this step"
          }
        )
    }

  /** Such as "inventory" or "head slot" */
  private def place(kind: Depository.Kind): String =
    kind.name.toLowerCase

  /** Such as "Logs (noted)" */
  private def itemName(item: Item.ID, noted: Boolean, cache: Cache): String =
    s"${cache.items(item).fullName}${if (noted) " (noted)" else ""}"

  /** Such as "A, B and C" */
  private def listed(names: List[String]): String =
    names match {
      case init :+ last if init.nonEmpty => s"${init.mkString(", ")} and $last"
      case _ => names.mkString
    }

  /** The item can be in the bank, for effects that put it there from nowhere */
  def isBankable(itemID: Item.ID): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        val item = cache.items(itemID)
        Either.cond(item.bankable != Item.Bankable.No, right = (), left = notBankable(item))
      }
    }

  private def notBankable(item: Item): String =
    s"${item.fullName} can't be banked"

  /** The item can be noted, for effects that add notes from nowhere */
  def isNoteable(itemID: Item.ID): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        val item = cache.items(itemID)
        Either.cond(item.noteable, right = (), left = notNoteable(item))
      }
    }

  private def notNoteable(item: Item): String =
    s"${item.fullName} can't be noted"

  /** The item can be moved that way in the game. The message gives the reason where it can. */
  def possibleRoute(move: MoveItem): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        val item = cache.items(move.item)
        Either.cond(
          ItemRoute.isPossible(move, item),
          right = (),
          left = move.target match {
            case Depository.Kind.Bank if item.bankable == Item.Bankable.No =>
              notBankable(item)
            case slot: Depository.Kind.EquipmentSlot =>
              item.equipmentType.map(Depository.Kind.EquipmentSlot.from) match {
                case None => s"${item.fullName} can't be equipped"
                case Some(own) if own != slot => s"${item.fullName} can't be equipped in the ${place(slot)}"
                case Some(_) if move.notedInSource => s"Noted ${item.fullName} can't be equipped"
                case Some(_) => fallback(move, item)
              }
            case _ if move.noteInTarget && !item.noteable =>
              notNoteable(item)
            case _ =>
              fallback(move, item)
          }
        )
      }

      private def fallback(move: MoveItem, item: Item): String =
        s"${item.fullName} can't be moved from the ${routePlace(move.source, move.notedInSource)} to the ${routePlace(move.target, move.noteInTarget)}"

      private def routePlace(kind: Depository.Kind, noted: Boolean): String =
        if (noted) s"${place(kind)} (noted)" else place(kind)
    }

  def skillUnlocked(skill: Skill): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        Either.cond(
          player.leagueStatus.skillsUnlocked.contains(skill),
          right = (),
          left = s"$skill isn't unlocked at this step"
        )
    }

  /** A gain until a target gains nothing once the skill has reached it */
  def belowTarget(skill: Skill, target: ExpTarget): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        val current = player.stats(skill)
        Either.cond(
          current.raw < target.goal.raw,
          right = (),
          left = target match {
            case ExpTarget.AtLevel(_) => s"$skill is already level ${Level.of(current)} at this step, so this gains no xp"
            case ExpTarget.AtExp(_) => s"$skill already has ${(current.raw / 10).withCommas} xp at this step, so this gains no xp"
          }
        )
      }
    }

  def hasLevel(skill: Skill, level: Level): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        Either.cond(
          Level.of(player.stats(skill)) >= level,
          right = (),
          left = s"$skill is below level $level at the start of this step"
        )
    }

  def questIncomplete(questID: Int): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        Either.cond(
          !player.completedQuests.contains(questID),
          right = (),
          left = s"${cache.quests(questID).name} has already been completed"
        )
    }

  def diaryTaskIncomplete(taskID: Int): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        Either.cond(
          !player.completedDiaryTasks.contains(taskID),
          right = (),
          left = s"\"${cache.diaryTasks(taskID).description}\" has already been completed"
        )
      }
    }

  def leagueTaskIncomplete(taskID: Int): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        Either.cond(
          !player.leagueStatus.completedTasks.contains(taskID),
          right = (),
          left = s"\"${cache.leagueTasks(taskID).description}\" has already been completed"
        )
    }

  def gridTileIncomplete(tileID: Int): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        Either.cond(
          !player.gridStatus.completedTiles.contains(tileID),
          right = (),
          left = s"\"${cache.gridTiles(tileID).description}\" has already been completed"
        )
    }

  def leagueTaskIsPartOfLeague(taskID: Int): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] = {
        val task = cache.leagueTasks(taskID)
        val league = settings.maybeLeaguePointScoring.map(_.league)
        Either.cond(
          // An unknown task has a problem of its own
          !cache.leagueTasks.contains(taskID) || league.exists(_.tierOf(task).nonEmpty),
          right = (),
          left = unavailable(task.description)
        )
      }
    }

  /** Grid Master is the only mode with a grid */
  def gridTileIsPartOfMode(tileID: Int): Validator =
    new Validator {
      def apply(player: Player, settings: Plan.Settings, cache: Cache): Either[String, Unit] =
        Either.cond(
          // An unknown tile has a problem of its own
          !cache.gridTiles.contains(tileID) || settings == Plan.Settings.Deferred(GridMaster),
          right = (),
          left = unavailable(cache.gridTiles(tileID).description)
        )
    }

  private def unavailable(task: String): String =
    s"The task \"$task\" is not available in your configured game mode"
}
