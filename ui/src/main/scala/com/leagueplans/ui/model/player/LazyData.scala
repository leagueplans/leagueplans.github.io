package com.leagueplans.ui.model.player

import io.circe.Decoder
import io.circe.scalajs.decodeJs

import scala.collection.immutable.AbstractMap
import scala.collection.mutable
import scala.scalajs.js

object LazyData {
  /** @param json entries as parsed from a data file, each with an `id`
    * @param missing gives what `apply` does for an ID that has no entry
    */
  def apply[T : Decoder](json: js.Array[js.Dynamic], missing: Int => T): LazyData[Int, T] =
    new LazyData[Int, T](keyed(json)(identity)) {
      override def default(id: Int): T = missing(id)
    }

  private[player] def keyed[K](json: js.Array[js.Dynamic])(toKey: Int => K): Map[K, js.Dynamic] =
    json.iterator.map(entry => toKey(entry.id.asInstanceOf[Int]) -> entry).toMap
}

/** Some of the game's data, decoded as it's first looked up, as decoding all of it takes long enough
  * to hold up showing a plan. Anything that goes through every entry decodes the rest.
  *
  * The data is checked before it's published, so an entry failing to decode is a bug. It's thrown
  * from wherever the entry was looked up.
  */
abstract class LazyData[K, V : Decoder] private[player] (json: Map[K, js.Dynamic]) extends AbstractMap[K, V] {
  private val decoded = mutable.Map.empty[K, V]

  def get(key: K): Option[V] =
    decoded.get(key).orElse(json.get(key).map { entry =>
      val value = decodeJs[V](entry).fold(error => throw error, identity)
      decoded.update(key, value)
      value
    })

  def iterator: Iterator[(K, V)] =
    json.keysIterator.map(key => key -> get(key).get)

  override def contains(key: K): Boolean = json.contains(key)
  override def keySet: Set[K] = json.keySet
  override def size: Int = json.size
  override def knownSize: Int = json.size

  // Nothing changes the data, so these only exist to satisfy Map
  def removed(key: K): Map[K, V] = Map.from(iterator).removed(key)
  def updated[W >: V](key: K, value: W): Map[K, W] = Map.from(iterator).updated(key, value)

  /** Decodes the entries that haven't been yet, `batchSize` at a time between other work, so that
    * they're ready before anything needs them all
    *
    * @param onFailure told if an entry can't be decoded, after which the rest are left
    */
  def decodeInBackground(batchSize: Int, onFailure: Throwable => Unit): Unit = {
    val remaining = json.keysIterator.filterNot(decoded.contains)

    def next(): Unit =
      try {
        var count = 0
        while (count < batchSize && remaining.hasNext) {
          get(remaining.next())
          count += 1
        }
        if (remaining.hasNext) js.timers.setTimeout(0)(next()): Unit
      } catch {
        case error: Throwable => onFailure(error)
      }

    next()
  }
}
