package com.leagueplans.ui.dom.planning.details

import com.leagueplans.common.model.Skill
import com.leagueplans.ui.model.plan.Effect
import com.leagueplans.ui.model.player.skill.Exp
import com.leagueplans.uicommon.dom.{ArrowText, InlineEdit}
import com.leagueplans.uicommon.utils.scala.IntOps.{withCommas, withoutCommas}
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.laminar.api.{L, nodeSeqToModifier, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The detail of an exp effect, "56 × 35 xp each", where the actions and the exp each can be
  * clicked to change them, as a move's places can */
object ExpDetail {
  /** @param gained what the multiplier makes of the exp, if it's worth saying */
  def editable(effect: Effect.GainExp, gained: String): RowContent.EditableDetail[Effect] =
    RowContent.EditableDetail(key = ("exp", effect.skill), around = ("", gained), draw = ExpDetail(_, _, _, _))

  /** @param actions the actions it takes here, as text, such as "23 actions" */
  def editableToTarget(skill: Skill, actions: String, gained: String): RowContent.EditableDetail[Effect] =
    RowContent.EditableDetail(key = ("exp to target", skill), around = (actions, gained), draw = toTarget(_, _, _, _))

  /** @param around the text around the numbers. What follows them is such as what the multiplier makes
    *               of the exp.
    * @param onStatus told what an edit's text comes to as it's typed, and `None` once it closes
    */
  def apply(
    effect: Signal[Effect],
    around: Signal[(before: String, after: String)],
    onChange: Observer[Effect],
    onStatus: Observer[Option[Either[String, Effect]]]
  ): L.Span =
    L.span(
      edit(effect, actionsOf(_).withCommas, actionsOf(_).toString, "actions", withActions, "numeric", onChange, onStatus),
      " × ",
      expEach(effect, withExpEach, onChange, onStatus),
      afterExpEach(around)
    )

  /** The detail of an effect aiming for a target with exp each, whose actions are worked out where
    * it applies, so only the exp each can be changed
    *
    * @param around the text around the number, which starts with the actions it takes here, such as
    *               "23 actions"
    */
  def toTarget(
    effect: Signal[Effect],
    around: Signal[(before: String, after: String)],
    onChange: Observer[Effect],
    onStatus: Observer[Option[Either[String, Effect]]]
  ): L.Span =
    L.span(
      L.text <-- around.map(around => s"${around.before} × "),
      expEach(effect, withTargetExpEach, onChange, onStatus),
      afterExpEach(around)
    )

  /** Follows the editable exp each, with a no-break space so that "xp" wraps with the number */
  private def afterExpEach(around: Signal[(before: String, after: String)]): L.Modifier[L.Span] =
    L.child <-- around.map(_.after).distinct.map(after => L.span(ArrowText(s"\u00a0xp each$after")))

  /** Changes the number of actions, keeping the exp each */
  def withActions(effect: Effect, text: String): Either[String, Effect] =
    effect match {
      case e: Effect.GainExp =>
        withoutCommas(text.trim).flatMap(_.toIntOption) match {
          case Some(n) if n >= 1 => withinLimit(e.expEach, n).map(_ => e.copy(actions = n))
          case _ => Left("Type a number of actions from 1")
        }
      case _ => Left("This effect has no actions")
    }

  /** Changes the exp each action gives, keeping the number of actions */
  def withExpEach(effect: Effect, text: String): Either[String, Effect] =
    effect match {
      case e: Effect.GainExp =>
        RowAmounts.parseExp(text).flatMap(each => withinLimit(each, e.actions).map(_ => e.copy(expEach = each)))
      case _ => Left("This effect has no actions")
    }

  def withTargetExpEach(effect: Effect, text: String): Either[String, Effect] =
    effect match {
      case e: Effect.GainExpToTarget => RowAmounts.parseExp(text).map(each => e.copy(expEach = Some(each)))
      case _ => Left("This effect has no actions")
    }

  private def withinLimit(each: Exp, actions: Int): Either[String, Unit] =
    Either.cond(
      each.raw.toLong * actions <= RowAmounts.maxExp.toLong * 10,
      (),
      s"An effect can hold at most ${RowAmounts.maxExp.withCommas} xp"
    )

  private def expEach(
    effect: Signal[Effect],
    parse: (Effect, String) => Either[String, Effect],
    onChange: Observer[Effect],
    onStatus: Observer[Option[Either[String, Effect]]]
  ): L.Span =
    edit(effect, expEachOf, expEachOf(_).replace(",", ""), "xp each", parse, "decimal", onChange, onStatus)

  private def actionsOf(effect: Effect): Int =
    effect match {
      case e: Effect.GainExp => e.actions
      case _ => 1
    }

  private def expEachOf(effect: Effect): String =
    effect match {
      case e: Effect.GainExp => e.expEach.toString
      case e: Effect.GainExpToTarget => e.expEach.fold("")(_.toString)
      case _ => ""
    }

  private def skillOf(effect: Effect): String =
    effect match {
      case e: Effect.GainExp => e.skill.toString
      case e: Effect.GainExpToTarget => e.skill.toString
      case _ => ""
    }

  /** @param shown the number on the button
    * @param startText what the box starts with
    * @param name what the number is, for screen readers
    */
  private def edit(
    effect: Signal[Effect],
    shown: Effect => String,
    startText: Effect => String,
    name: String,
    parse: (Effect, String) => Either[String, Effect],
    inputMode: String,
    onChange: Observer[Effect],
    onStatus: Observer[Option[Either[String, Effect]]]
  ): L.Span =
    InlineEdit[Effect](
      value = effect,
      display = effect.map(shown).distinct.map(L.span(L.cls(Styles.number), _)),
      label = effect.map(effect => s"${skillOf(effect)} $name").distinct,
      toText = startText,
      parse = parse,
      onCommit = onChange,
      onStatus = onStatus,
      inputMode = inputMode
    ).amend(L.cls(Styles.edit))

  @js.native @JSImport("/styles/planning/details/expDetail.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val edit: String = js.native
    val number: String = js.native
  }
}
