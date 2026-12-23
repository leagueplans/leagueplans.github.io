package com.leagueplans.ui.storage.local

import scala.collection.mutable
import scala.scalajs.js

/** Tests run without local storage, so this stands one in for the browser's */
object LocalStorageStandIn {
  /** Returns the result of `f`, along with what's in storage after it's run */
  def during[T](stored: (String, String)*)(f: => T): (T, Map[String, String]) = {
    val entries = mutable.LinkedHashMap(stored*)
    val storage = js.Dynamic.literal(
      getItem = ((key: String) => entries.get(key).orNull): js.Function1[String, String],
      setItem = ((key: String, value: String) => entries(key) = value): js.Function2[String, String, Unit],
      removeItem = ((key: String) => entries -= key): js.Function1[String, Unit],
      key = ((index: Int) => entries.keys.drop(index).headOption.orNull): js.Function1[Int, String]
    )
    js.Object.defineProperty(
      storage.asInstanceOf[js.Object],
      "length",
      js.Dynamic.literal(get = (() => entries.size): js.Function0[Int]).asInstanceOf[js.PropertyDescriptor]
    )

    val global = js.Dynamic.global.globalThis
    global.updateDynamic("window")(js.Dynamic.literal(localStorage = storage))
    try (f, entries.toMap)
    finally js.special.delete(global, "window")
  }
}
