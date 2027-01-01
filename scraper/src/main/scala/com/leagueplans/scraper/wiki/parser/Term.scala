package com.leagueplans.scraper.wiki.parser

import com.leagueplans.scraper.wiki.model.PageDescriptor

import scala.util.chaining.scalaUtilChainingOps

sealed trait Term

object Term {
  // {{^}} redirects to {{Void}}
  private val voidNames = Set("void", "^")

  /** Removes what the page doesn't show, then joins the text on either side and trims the ends.
    *
    * Parameters' values have to be tidied before the template that they belong to is made, as
    * that ignores any that are blank.
    */
  private[parser] def tidy(terms: List[Term]): List[Term] =
    joinText(terms.map(term => Option.when(!isHidden(term))(term)))

  /** Editors use the wiki's void template like a comment: `|id = beta31659{{^|alpha=31071}}` */
  private def isHidden(term: Term): Boolean =
    term match {
      case _: Comment => true
      case template: Template => voidNames.contains(template.name.toLowerCase)
      case _ => false
    }

  /** Makes each run of text a single term, and trims the ends of the list.
    *
    * @param terms what's in order on the page, with `None` for anything that isn't to be shown. If
    *              that had whitespace on both sides, only what came before it is kept, or it would
    *              leave two spaces in a row.
    */
  def joinText(terms: List[Option[Term]]): List[Term] = {
    val (reversed, _) = terms.foldLeft((List.empty[Term], false)) {
      case ((acc, _), None) =>
        (acc, true)
      case ((Unstructured(start) :: acc, afterHidden), Some(Unstructured(end))) =>
        val isSpaced = afterHidden && start.lastOption.exists(_.isWhitespace)
        (Unstructured(start + (if (isSpaced) end.stripLeading else end)) :: acc, false)
      case ((acc, _), Some(term)) =>
        (term :: acc, false)
    }
    trimEnd(trimStart(reversed.reverse))
  }

  private def trimStart(terms: List[Term]): List[Term] =
    terms match {
      case Unstructured(raw) :: tail if raw.isBlank => tail
      case Unstructured(raw) :: tail => Unstructured(raw.stripLeading) :: tail
      case _ => terms
    }

  private def trimEnd(terms: List[Term]): List[Term] =
    terms match {
      case init :+ Unstructured(raw) if raw.isBlank => init
      case init :+ Unstructured(raw) => init :+ Unstructured(raw.stripTrailing)
      case _ => terms
    }

  final case class Unstructured(raw: String) extends Term

  sealed trait Structured extends Term

  /** A note for editors, which the page doesn't show. Parsed pages don't have any, as they're removed
    * along with anything else that's hidden. */
  final case class Comment(raw: String) extends Structured

  final case class Header(raw: String, level: Int) extends Structured

  final case class Link(pageName: PageDescriptor.Name, text: String) extends Structured

  final case class Function(name: String, params: List[List[Term]]) extends Structured

  object Template {
    final case class Object(namedParams: Map[String, List[Term]], anonParams: List[List[Term]])

    sealed trait Parameter

    object Parameter {
      final case class Anonymous(value: List[Term]) extends Parameter
      final case class Named(name: String, version: Version, value: List[Term]) extends Parameter

      sealed trait Version

      object Version {
        final case class Number(raw: Int) extends Version
        case object Default extends Version
      }
    }

    def from(name: String, params: List[Parameter]): Template =
      params
        .foldLeft((Map.empty[Parameter.Version, Map[String, List[Term]]], List.empty[List[Term]])) {
          // A named parameter left blank is treated as never having been given, as the wiki's
          // infoboxes treat it. So `|bankable1 = ` means the item's bankability is unspecified
          // rather than an unreadable value, and a version left blank falls back to the default.
          case (acc, p: Parameter.Named) if isBlank(p.value) =>
            acc

          case ((namedParams, anonParams), p: Parameter.Named) =>
            val currentParams = namedParams.getOrElse(p.version, Map.empty)
            val updatedParams = currentParams + (p.name -> p.value)
            (namedParams + (p.version -> updatedParams), anonParams)

          case ((namedParams, anonParams), p: Parameter.Anonymous) =>
            (namedParams, anonParams :+ p.value)
        }
        .pipe((namedParams, anonParams) => Template(name, namedParams, anonParams))

    private def isBlank(value: List[Term]): Boolean =
      value.forall {
        case Unstructured(raw) => raw.isBlank
        case _ => false
      }
  }

  final class Template private (
    val name: String,
    namedParams: Map[Template.Parameter.Version, Map[String, List[Term]]],
    val anonParams: List[List[Term]]
  ) extends Structured {
    lazy val objects: Set[Template.Object] =
      objectsInOrder.toSet

    /** An object for each version, in order of their numbers */
    lazy val objectsInOrder: Vector[Template.Object] =
      versions.toVector.sortBy(_.raw).map { v =>
        val defaultParams = namedParams.getOrElse(Template.Parameter.Version.Default, Map.empty)
        val definedParams = namedParams.getOrElse(v, Map.empty)
        Template.Object(defaultParams ++ definedParams, anonParams)
      }

    private val versions: Set[Template.Parameter.Version.Number] =
      namedParams
        .keySet
        .map {
          case n: Template.Parameter.Version.Number => n
          case Template.Parameter.Version.Default => Template.Parameter.Version.Number(1)
        }

    override def toString: String =
      s"Template($name, $namedParams, $anonParams)"
  }
}
