package com.leagueplans.shareworker.cloudflare

import scala.scalajs.js
import scala.scalajs.js.typedarray.Int8Array

/** A bucket of files in Cloudflare's R2
  * ([[https://developers.cloudflare.com/r2/api/workers/workers-api-reference/ reference]]) */
trait R2Bucket extends js.Object {
  def head(key: String): js.Promise[R2Object | Null]
  def get(key: String): js.Promise[R2Object | Null]
  def put(key: String, value: String | Int8Array, options: R2PutOptions): js.Promise[R2Object | Null]
  def delete(keys: js.Array[String]): js.Promise[Unit]
}

trait R2Object extends js.Object {
  val customMetadata: js.Dictionary[String]
}

trait R2PutOptions extends js.Object {
  var httpMetadata: js.UndefOr[R2HTTPMetadata] = js.undefined
  var customMetadata: js.UndefOr[js.Dictionary[String]] = js.undefined
}

trait R2HTTPMetadata extends js.Object {
  var contentType: js.UndefOr[String] = js.undefined
  var contentDisposition: js.UndefOr[String] = js.undefined
  var cacheControl: js.UndefOr[String] = js.undefined
}
