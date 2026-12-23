package com.leagueplans.ui.projection.calculation.validation

import com.leagueplans.ui.model.plan.Requirement
import com.leagueplans.ui.model.plan.Requirement.*
import com.leagueplans.ui.model.player.item.{Depository, EquipPlan}
import com.leagueplans.ui.model.player.mode.Mode
import com.leagueplans.ui.model.player.{Cache, Player}

sealed trait RequirementValidator[R <: Requirement] {
  def validate(requirement: R)(player: Player, league: Option[Mode.League], cache: Cache): List[String]
}

object RequirementValidator {
  def validate(requirements: List[Requirement])(
    player: Player,
    league: Option[Mode.League],
    cache: Cache
  ): List[String] =
    requirements.flatMap(validate(_)(player, league, cache))

  def validate(requirement: Requirement)(
    player: Player,
    league: Option[Mode.League],
    cache: Cache
  ): List[String] =
    requirement match {
      case r: SkillLevel => levelValidator.validate(r)(player, league, cache)
      case r: Holds => holdsValidator.validate(r)(player, league, cache)
      case r: And => andValidator.validate(r)(player, league, cache)
      case r: Or => orValidator.validate(r)(player, league, cache)
    }

  private val levelValidator: RequirementValidator[SkillLevel] =
    new RequirementValidator[SkillLevel] {
      def validate(requirement: SkillLevel)(
        player: Player,
        league: Option[Mode.League],
        cache: Cache
      ): List[String] =
        Validator.hasLevel(requirement.skill, requirement.level)(player, league, cache) match {
          case Left(error) => List(error)
          case Right(()) => List.empty
        }
    }

  private val holdsValidator: RequirementValidator[Holds] =
    new RequirementValidator[Holds] {
      def validate(requirement: Holds)(
        player: Player,
        league: Option[Mode.League],
        cache: Cache
      ): List[String] = {
        val item = cache.items(requirement.item)
        val slots = Depository.Kind.EquipmentSlot.values.toList.filter(EquipPlan.fits(item, _))
        val places = requirement.where match {
          case Where.Inventory => List(Depository.Kind.Inventory)
          case Where.Equipped => slots
          case Where.InventoryOrEquipped => Depository.Kind.Inventory +: slots
        }
        val held = places.exists(player.get(_).count(item.id, noted = false) > 0)
        if (held) List.empty else List(s"${item.fullName} isn't ${requirement.where.description} at the start of this step")
      }
    }

  private val andValidator: RequirementValidator[And] =
    new RequirementValidator[And] {
      def validate(requirement: And)(
        player: Player,
        league: Option[Mode.League],
        cache: Cache
      ): List[String] =
        RequirementValidator.validate(requirement.left)(player, league, cache) ++
          RequirementValidator.validate(requirement.right)(player, league, cache)
    }

  private val orValidator: RequirementValidator[Or] =
    new RequirementValidator[Or] {
      def validate(requirement: Or)(
        player: Player,
        league: Option[Mode.League],
        cache: Cache
      ): List[String] =
        RequirementValidator.validate(requirement.left)(player, league, cache) match {
          case Nil => List.empty
          case leftErrors =>
            RequirementValidator.validate(requirement.right)(player, league, cache) match {
              case Nil => List.empty
              case rightErrors => leftErrors ++ rightErrors
            }
        }
    }
}
