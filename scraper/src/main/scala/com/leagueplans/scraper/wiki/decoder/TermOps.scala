package com.leagueplans.scraper.wiki.decoder

import com.leagueplans.scraper.wiki.parser.Term
import com.leagueplans.scraper.wiki.parser.Term.*

import scala.reflect.TypeTest

object TermOps {
  extension (self: Template.Object) {
    def decode[T](name: String)(f: List[Term] => DecoderResult[T]): DecoderResult[T] =
      decodeOpt[T](name)(f).flatMap(
        _.toRight(left = DecoderException(s"Parameter [$name] not defined"))
      )

    def decodeOpt[T](name: String)(f: List[Term] => DecoderResult[T]): DecoderResult[Option[T]] =
      self.namedParams.get(name) match {
        case None => Right(None)
        case Some(terms) =>
          f(terms) match {
            case Right(t) => Right(Some(t))
            case Left(error) => Left(DecoderException(s"Decoding [$name] failed: $error"))
          }
      }
  }

  extension (self: List[Term]) {
    def as[T <: Term](using TypeTest[Term, T]): DecoderResult[T] =
      asOpt[T].flatMap(
        _.toRight(left = DecoderException("No terms defined"))
      )

    def asOpt[T <: Term](using TypeTest[Term, T]): DecoderResult[Option[T]] =
      self match {
        case Nil => Right(None)
        case (t: T) :: Nil => Right(Some(t))
        case _ :: Nil => Left(DecoderException("Unexpected term type"))
        case _ => Left(DecoderException(s"More than one term found [$self]"))
      }

    def asBoolean: DecoderResult[Boolean] =
      as[Unstructured].flatMap(_.asBoolean)

    /** Transforms the structured terms, leaving out those that become nothing, then joins each run
      * of text into a single term */
    def collapse(transform: Structured => Option[Term]): List[Term] =
      Term
        .joinText(self.map {
          case blob: Unstructured => Some(blob)
          case term: Structured => transform(term)
        })
        .map {
          case Unstructured(raw) => Unstructured(raw.replaceAll(s"\\s*$bullet\\s*", bullet))
          case term => term
        }
  }

  extension (self: Unstructured) {
    def asBoolean: DecoderResult[Boolean] =
      self.raw.toLowerCase match {
        case "yes" => Right(true)
        case "no" => Right(false)
        case other => Left(DecoderException(s"Expected boolean but found [$other]"))
      }
  }

  extension (self: Structured) {
    def simplifiedText: Option[Term] =
      self match {
        case template: Template =>
          if (ignoredTemplates.contains(template.name.toLowerCase))
            None
          else if (template.name == "*")
            Some(Unstructured(bullet))
          else
            Some(template)
        case header: Header =>
          Some(Unstructured(header.raw))
        case link: Link =>
          Some(Unstructured(link.text))
        case _: Function | _: Comment =>
          None
      }
  }

  // What the wiki's {{*}} template becomes. It can have whitespace on either side on the page.
  private val bullet = "\n- "

  private val ignoredTemplates: Set[String] =
    Set("sic", "scp", "bug")
}
