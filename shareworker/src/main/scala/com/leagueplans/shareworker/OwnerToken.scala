package com.leagueplans.shareworker

import org.scalajs.dom.{HashAlgorithm, crypto}

import java.nio.charset.StandardCharsets
import java.util.Base64
import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js.Thenable.Implicits.thenable2future
import scala.scalajs.js.typedarray.{AB2TA, ArrayBuffer, Int8Array, TA2AB}

/** Proves that someone shared a plan, and so may stop sharing it. Only their browser keeps it. */
opaque type OwnerToken = String

object OwnerToken {
  /** What's stored to check a token against, which is no use for making one */
  opaque type Hash = String

  object Hash {
    def fromString(raw: String): Hash = raw
    extension (hash: Hash) def asString: String = hash
  }

  def random(): OwnerToken =
    Base64.getUrlEncoder.withoutPadding.encodeToString(Randomness.bytes(32))

  /** Takes the token from an `Authorization` header */
  def fromHeader(header: String): Option[OwnerToken] =
    header match {
      case s"Bearer $token" if token.nonEmpty => Some(token)
      case _ => None
    }

  extension (token: OwnerToken) {
    def asString: String = token

    def hash(using ExecutionContext): Future[Hash] = {
      val bytes = token.getBytes(StandardCharsets.UTF_8).toTypedArray
      crypto.subtle
        .digest(HashAlgorithm.`SHA-256`, bytes)
        .map(digest => new Int8Array(digest.asInstanceOf[ArrayBuffer]).toArray.map(b => f"${b & 0xff}%02x").mkString)
    }
  }
}
