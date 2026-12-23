package com.leagueplans.uicommon.dom.form

import com.leagueplans.uicommon.facades.fusejs.FuseOptions
import com.leagueplans.uicommon.wrappers.fusejs.Fuse
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.L

import scala.scalajs.js
import scala.scalajs.js.JSConverters.iterableOnceConvertible2JSRichIterableOnce

object FuseSearch {
  /** Fuse searches everything again for each 32 characters it's given, so a longer text than this
    * takes several times as long, and can freeze the page */
  val quickLength: Int = 32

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

  /** @param maxLength how much of what's typed to search for. Texts that only differ after that can't
    *                  be told apart. */
  def apply[T](
    fuse: Fuse[T],
    id: String,
    initial: String,
    maxResults: Int,
    maxLength: Int
  ): (L.Input, L.Label, Signal[Option[List[T]]])  = {
    val (input, label, query) = TextInput(TextInput.Type.Search, id, initial)

    val results = query.composeChanges(_.debounce(ms = 200)).map {
      case "" => None
      case q => Some(search(fuse, q, maxResults, maxLength))
    }

    (input, label, results)
  }

  private[form] def search[T](fuse: Fuse[T], query: String, maxResults: Int, maxLength: Int): List[T] =
    fuse.search(query.take(maxLength), maxResults)
}
