package com.leagueplans.uicommon.dom.form

import com.raquo.airstream.core.{EventStream, Signal}
import com.raquo.laminar.api.L
import io.circe.Decoder
import io.circe.parser.decode

object JsonFileInput {
  def apply[T : Decoder](id: String, onError: Throwable => Unit): (L.Input, L.Label, Signal[Option[T]]) =
    ValidatedFileInput(id, accept = ".json", onError)(file =>
      EventStream.fromJsPromise(file.text()).map(decode[T])
    )
}
