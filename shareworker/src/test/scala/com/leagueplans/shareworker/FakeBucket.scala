package com.leagueplans.shareworker

import com.leagueplans.shareworker.cloudflare.{R2Bucket, R2HTTPMetadata, R2Object, R2PutOptions}

import scala.collection.mutable
import scala.scalajs.js
import scala.scalajs.js.typedarray.{Int8Array, TA2AB}

object FakeBucket {
  final case class File(content: String | Array[Byte], http: Option[R2HTTPMetadata], custom: Map[String, String])
}

/** Keeps files in memory */
final class FakeBucket extends R2Bucket {
  private val stored = mutable.Map.empty[String, FakeBucket.File]

  def files: Map[String, FakeBucket.File] = stored.toMap

  def head(key: String): js.Promise[R2Object | Null] =
    js.Promise.resolve[R2Object | Null](stored.get(key) match {
      case Some(file) => new R2Object { val customMetadata: js.Dictionary[String] = js.Dictionary(file.custom.toSeq*) }
      case None => null
    })

  def get(key: String): js.Promise[R2Object | Null] = head(key)

  def put(key: String, value: String | Int8Array, options: R2PutOptions): js.Promise[R2Object | Null] = {
    val content = value match {
      case text: String => text
      case bytes: Int8Array => bytes.toArray
    }
    stored += key -> FakeBucket.File(content, options.httpMetadata.toOption, options.customMetadata.toOption.fold(Map.empty)(_.toMap))
    head(key)
  }

  def delete(keys: js.Array[String]): js.Promise[Unit] = {
    stored --= keys
    js.Promise.resolve[Unit](())
  }
}
