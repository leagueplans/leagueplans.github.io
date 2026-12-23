package com.leagueplans.uicommon.dom.form

import com.leagueplans.uicommon.facades.fusejs.FuseOptions
import com.leagueplans.uicommon.wrappers.fusejs.Fuse
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.L

import scala.scalajs.js
import scala.scalajs.js.JSConverters.iterableOnceConvertible2JSRichIterableOnce

object FuseSearch {
  /** For searching names and descriptions. By default, Fuse rules out matches after about the first
    * 60 characters, and accepts any that are vaguely like what was typed: "shark" found 317 league
    * tasks, of which 4 mention sharks.
    *
    * @param fields the fields to search */
  def textOptions(fields: String*): FuseOptions =
    new FuseOptions {
      keys = js.defined(fields.toJSArray)
      // Close enough to forgive a typo
      threshold = js.defined(0.3)
      // Matches later in the text cost a little, rather than being ruled out
      distance = js.defined(1000)
    }

  def apply[T](
    fuse: Fuse[T],
    id: String,
    initial: String,
    maxResults: Int
  ): (L.Input, L.Label, Signal[Option[List[T]]])  = {
    val (input, label, query) = TextInput(TextInput.Type.Search, id, initial)

    val results = query.composeChanges(_.debounce(ms = 200)).map {
      case "" => None
      case q => Some(fuse.search(q, maxResults))
    }

    (input, label, results)
  }
}
