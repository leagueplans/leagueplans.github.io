package com.leagueplans.ui.projection.calculation.validation

import com.leagueplans.ui.model.plan.Effect.*
import com.leagueplans.ui.model.plan.{Effect, ItemChange, ItemQuantity, Plan}
import com.leagueplans.ui.model.player.item.{Depository, EquipPlan}
import com.leagueplans.ui.model.player.shop.Purchases
import com.leagueplans.ui.model.player.{Cache, Player}

sealed trait EffectValidator[E <: Effect] {
  def validate(effect: E)(
    preEffectPlayer: Player,
    postEffectPlayer: Player,
    settings: Plan.Settings,
    cache: Cache
  ): List[String]
}

object EffectValidator {
  def validate(effect: Effect)(
    preEffectPlayer: Player,
    postEffectPlayer: Player,
    settings: Plan.Settings,
    cache: Cache,
    purchases: Purchases
  ): List[String] =
    effect match {
      case e: GainExp => gainExpValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: AddItem => addItemValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: MoveItem => moveItemValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: UnlockSkill => unlockSkillValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: CompleteQuest => completeQuestValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: CompleteDiaryTask => completeDiaryTaskValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: CompleteLeagueTask => completeLeagueTaskValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: CompleteGridTile => completeGridTileValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: DepositAll => depositAllValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case SetBankPin => setBankPinValidator.validate(SetBankPin)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: BuyBankSpace => buyBankSpaceValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: GainExpToTarget => gainExpToTargetValidator.validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
      case e: BuyFromShop => buyFromShopValidator(purchases).validate(e)(preEffectPlayer, postEffectPlayer, settings, cache)
    }

  private def buyFromShopValidator(purchases: Purchases): EffectValidator[BuyFromShop] =
    from(
      pre = buy => List(
        Validator.soldAt(buy, purchases),
        Validator.wholeBundles(buy, purchases),
        Validator.affordable(buy, purchases)
      ),
      post = _ => List(Validator.depositorySize(Depository.Kind.Inventory))
    )

  private val gainExpToTargetValidator: EffectValidator[GainExpToTarget] =
    from(
      pre = gain => List(Validator.skillUnlocked(gain.skill), Validator.belowTarget(gain.skill, gain.target)),
      post = _ => List.empty
    )

  private val setBankPinValidator: EffectValidator[SetBankPin.type] =
    from(
      pre = _ => List(Validator.bankPinUnset),
      post = _ => List.empty
    )

  private val buyBankSpaceValidator: EffectValidator[BuyBankSpace] =
    from(
      pre = buy => List(Validator.nextBankBlock(buy.block), Validator.coinsForBankBlock(buy.block)),
      post = _ => List.empty
    )

  private val gainExpValidator: EffectValidator[GainExp] =
    from(
      pre = gain => List(Validator.skillUnlocked(gain.skill)),
      post = _ => List.empty
    )

  private val addItemValidator: EffectValidator[AddItem] =
    from(
      pre = add => {
        // Taking such an item away again is how a plan would put it right
        val impossible =
          if (add.change.removes) List.empty
          else List(
            Option.when(add.target == Depository.Kind.Bank)(Validator.isBankable(add.item)),
            Option.when(add.note)(Validator.isNoteable(add.item))
          ).flatten
        impossible ++ (add.change match {
          case ItemChange.By(n) if n < 0 => List(Validator.hasItem(add.target, add.item, add.note, -n))
          case ItemChange.By(_) => List.empty
          case ItemChange.Fill | ItemChange.Empty => List(Validator.allComesToSome(add))
        })
      },
      post = add => if (add.change.removes) List.empty else List(Validator.depositorySize(add.target))
    )

  private val moveItemValidator: EffectValidator[MoveItem] =
    new EffectValidator[MoveItem] {
      def validate(move: MoveItem)(
        preEffectPlayer: Player,
        postEffectPlayer: Player,
        settings: Plan.Settings,
        cache: Cache
      ): List[String] = {
        // Equipping can displace items, which have to fit where they go
        val filled = (move.target +: EquipPlan.displaced(move, preEffectPlayer, cache.items).map(_.target)).distinct
        from[MoveItem](
          pre = move => Validator.possibleRoute(move) +: (move.quantity match {
            case ItemQuantity.Exact(n) => List(Validator.hasItem(move.source, move.item, move.notedInSource, n))
            case ItemQuantity.Max => List(Validator.allComesToSome(move))
          }),
          post = _ => filled.map(Validator.depositorySize)
        ).validate(move)(preEffectPlayer, postEffectPlayer, settings, cache)
      }
    }

  private val depositAllValidator: EffectValidator[DepositAll] =
    from(
      pre = deposit => List(Validator.somethingToDeposit(deposit.source)),
      post = _ => List(Validator.depositorySize(Depository.Kind.Bank))
    )

  private val unlockSkillValidator: EffectValidator[UnlockSkill] =
    from(
      pre = _ => List.empty,
      post = _ => List.empty
    )

  private val completeQuestValidator: EffectValidator[CompleteQuest] =
    from(
      pre = effect => List(Validator.questIncomplete(effect.quest)),
      post = _ => List.empty
    )

  private val completeDiaryTaskValidator: EffectValidator[CompleteDiaryTask] =
    from(
      pre = effect => List(Validator.diaryTaskIncomplete(effect.task)),
      post = _ => List.empty
    )

  private val completeLeagueTaskValidator: EffectValidator[CompleteLeagueTask] =
    from(
      pre = effect => List(Validator.leagueTaskIncomplete(effect.task), Validator.leagueTaskIsPartOfLeague(effect.task)),
      post = _ => List.empty
    )

  private val completeGridTileValidator: EffectValidator[CompleteGridTile] =
    from(
      pre = effect => List(Validator.gridTileIncomplete(effect.tile), Validator.gridTileIsPartOfMode(effect.tile)),
      post = _ => List.empty
    )

  private def from[E <: Effect](
    pre: E => List[Validator],
    post: E => List[Validator]
  ): EffectValidator[E] =
    new EffectValidator[E] {
      def validate(effect: E)(
        preEffectPlayer: Player,
        postEffectPlayer: Player,
        settings: Plan.Settings,
        cache: Cache
      ): List[String] =
        collectErrors(pre(effect))(preEffectPlayer, settings, cache) ++
          collectErrors(post(effect))(postEffectPlayer, settings, cache)

      private def collectErrors(validators: List[Validator])(
        player: Player,
        settings: Plan.Settings,
        cache: Cache
      ): List[String] =
        validators
          .map(_.apply(player, settings, cache))
          .collect { case Left(error) => error }
    }
}
