package com.leagueplans.ui.model.player.skill

import com.leagueplans.common.model.Skill
import com.leagueplans.ui.model.plan.ExpTarget
import com.leagueplans.uicommon.utils.scala.IntOps.{withCommas, withoutCommas}

/** Works out the base exp a skill card's form adds, and what it comes to after the multiplier.
  *
  * The form takes a number of actions and the exp each gives, and a target to aim for. A target
  * works out the actions that reach it, or with no exp each, the least exp that reaches it.
  *
  * The multiplier is the one where the effect lands, because that's how effects are applied: an
  * exp effect is multiplied by the multiplier in place at its start.
  */
object ExpGain {
  enum TargetKind {
    case Level, Exp
  }

  /** The form's text, as typed */
  final case class Draft(actions: String, expEach: String, target: String, targetKind: TargetKind)

  /** What the form would add
    *
    * @param base the exp before the multiplier
    * @param actions the number of actions, which is 1 for a gain of the least that a target needs
    * @param actionsToTarget the actions that reach the target, if a target worked them out
    * @param target the target, if one was typed, which makes the effect work its exp out where it
    *               applies
    * @param expEach the exp each action gives, if it was typed
    * @param gained the exp after the multiplier
    * @param nothingYet why the gain adds nothing as the plan stands, if its target has already been
    *                   reached. It can still be added, as an earlier step could change.
    */
  final case class Gain(
    base: Exp,
    actions: Int,
    actionsToTarget: Option[Int],
    target: Option[ExpTarget],
    expEach: Option[Exp],
    gained: Exp,
    from: Level,
    to: Level,
    nothingYet: Option[String]
  )

  /** Why the form can't add anything yet */
  enum Problem {
    /** Nothing that adds exp has been typed */
    case Incomplete
    case Invalid(message: String)
  }

  def apply(draft: Draft, skill: Skill, current: Exp, multiplier: Double): Either[Problem, Gain] =
    for {
      _ <- Either.cond(multiplier > 0, (), Problem.Invalid(s"$skill gains no xp."))
      each <- expEach(draft.expEach, skill)
      target <- target(draft)
      reached = target.filter(_.goal.raw <= current.raw)
      (base, actions, fromTarget) <- (each, target.map(_.goal)) match {
        case (each, Some(_)) if reached.nonEmpty =>
          Right((0L, if (each.isEmpty) 1 else 0, each.map(_ => 0)))
        case (Some(each), Some(target)) =>
          val n = actionsUntil(target, current, each, multiplier)
          Right((each.raw.toLong * n, n, Some(n)))
        case (None, Some(target)) =>
          Right((baseUntil(target, current, multiplier), 1, None))
        case (Some(each), None) =>
          actionCount(draft.actions).map(n => (each.raw.toLong * n, n, None))
        case (None, None) =>
          Left(Problem.Incomplete)
      }
      // A target is at most 200M, so reaching it may only pass 200M by rounding up, which the game
      // stops at anyway
      gain <- withinLimits(skill, base, current, multiplier, mayPassMax = target.nonEmpty)
    } yield gain.copy(
      actions = actions,
      actionsToTarget = fromTarget,
      target = target,
      expEach = each,
      nothingYet = reached.map(describeReached(_, skill, current))
    )

  private def describeReached(target: ExpTarget, skill: Skill, current: Exp): String =
    target match {
      case ExpTarget.AtLevel(_) => s"$skill is already level ${Level.of(current)}, so this gains nothing for now."
      case ExpTarget.AtExp(_) => s"$skill already has ${(current.raw / 10).withCommas} xp, so this gains nothing for now."
    }

  /** What an effect aiming for a target gains where it applies
    *
    * @param actions the actions it takes, when they give exp each
    * @param gained the exp after the multiplier
    */
  final case class ToTarget(actions: Option[Int], gained: Exp)

  def toTarget(target: Exp, current: Exp, each: Option[Exp], multiplier: Double): ToTarget =
    if (target.raw <= current.raw || multiplier <= 0) ToTarget(each.map(_ => 0), Exp(0))
    else
      each match {
        case Some(each) =>
          val n = actionsUntil(target, current, each, multiplier)
          // As a Long, since the actions can come to more than an Int holds before the 200M cap
          ToTarget(Some(n), multiplied(each.raw.toLong * n, current, multiplier))
        case None =>
          ToTarget(None, multiplied(baseUntil(target, current, multiplier), current, multiplier))
      }

  /** How many actions of the given exp reach the target exp */
  def actionsUntil(target: Exp, current: Exp, each: Exp, multiplier: Double): Int =
    math.ceil((target.raw - current.raw) / (each.raw * multiplier) - 1e-9).toInt.max(1)

  /** The least base exp that reaches the target exp, in tenths. The game gives base exp in tenths and
    * then multiplies it, so this can pass the target: at 3×, exp is only ever gained 0.3 at a time. */
  private def baseUntil(target: Exp, current: Exp, multiplier: Double): Long =
    math.ceil((target.raw - current.raw) / multiplier - 1e-9).toLong

  /** What base exp, in tenths, comes to after the multiplier, stopping at the most a skill can have */
  private def multiplied(base: Long, current: Exp, multiplier: Double): Exp =
    Exp.tenths(((current.raw + base * multiplier).min(Exp.max.raw) - current.raw).toInt)

  /** Exp each action gives, to the tenth that exp is kept to. Blank is none. */
  private def expEach(text: String, skill: Skill): Either[Problem, Option[Exp]] =
    decimal(text).flatMap {
      case "" => Right(None)
      case text =>
        text.toDoubleOption.map(each => math.round(each * 10)).filter(_ > 0) match {
          case Some(tenths) if tenths > Exp.max.raw => Left(pastMax(skill))
          case Some(tenths) => Right(Some(Exp.tenths(tenths.toInt)))
          case None => Left(Problem.Invalid("Type the xp one action gives, such as 25 or 17.5."))
        }
    }

  private def actionCount(text: String): Either[Problem, Int] =
    withoutCommas(text.trim).flatMap(_.toIntOption).filter(_ >= 1).toRight(Problem.Invalid("Type a number of actions from 1."))

  /** The target, as typed. Blank is no target. Targets that every skill starts at are refused, as
    * no change to the plan could make them gain anything. */
  private def target(draft: Draft): Either[Problem, Option[ExpTarget]] = {
    val text = draft.target.trim
    if (text.isEmpty) Right(None)
    else
      draft.targetKind match {
        case TargetKind.Level =>
          withoutCommas(text).flatMap(_.toIntOption) match {
            case Some(n) if n > 99 => Left(Problem.Invalid("Levels stop at 99. Switch the target to xp to aim past it."))
            case Some(n) if n >= 2 => Right(Some(ExpTarget.AtLevel(Level(n))))
            case _ => Left(Problem.Invalid("Type a level from 2 to 99, such as 30."))
          }
        case TargetKind.Exp =>
          decimal(text).map(_.toDoubleOption).flatMap {
            case Some(xp) if xp > Exp.max.raw / 10 => Left(Problem.Invalid(s"A skill can have at most ${(Exp.max.raw / 10).withCommas} xp."))
            case Some(xp) if math.round(xp * 10) > 0 => Right(Some(ExpTarget.AtExp(Exp.tenths(math.round(xp * 10).toInt))))
            case _ => Left(Problem.Invalid("Type an amount of xp, such as 13034431."))
          }
      }
  }

  /** A skill stops at 200M exp, so a gain that would pass it is refused rather than cut short */
  private def withinLimits(
    skill: Skill,
    base: Long,
    current: Exp,
    multiplier: Double,
    mayPassMax: Boolean
  ): Either[Problem, Gain] = {
    val total = current.raw + base * multiplier
    Either.cond(
      mayPassMax || (base <= Exp.max.raw && total <= Exp.max.raw),
      {
        val baseExp = Exp.tenths(base.min(Exp.max.raw).toInt)
        val gainedExp = multiplied(base, current, multiplier)
        Gain(baseExp, 1, None, None, None, gainedExp, Level.of(current), Level.of(current + gainedExp), None)
      },
      pastMax(skill)
    )
  }

  private def pastMax(skill: Skill): Problem =
    Problem.Invalid(s"That would take $skill past ${(Exp.max.raw / 10).withCommas} xp, the most a skill can have.")

  private def decimal(text: String): Either[Problem, String] =
    withoutCommas(text.trim).toRight(Problem.Invalid("Use a point for decimals, as in 17.5."))
}
