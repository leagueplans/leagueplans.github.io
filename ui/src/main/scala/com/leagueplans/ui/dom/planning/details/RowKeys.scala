package com.leagueplans.ui.dom.planning.details

object RowKeys {
  /** A value in the list, with the key that tells its row apart */
  final case class Keyed[+T](key: Int, value: T)
}

/** Gives the values of a list, such as a step's effects, keys that their rows can be told apart by.
  *
  * The values have no IDs, so a key goes with its value as the list changes, and equal values get
  * different keys. When a row is edited from the row itself, it keeps its key, so that the row stays on
  * the page, and a click on something in it that saves the edit still lands. A value that changes any
  * other way, such as by undo, gets a new key. That replaces the row, along with anything being typed in
  * it, which would otherwise be saved over the change.
  */
final class RowKeys[T] {
  import RowKeys.Keyed

  private var rows = List.empty[Keyed[T]]
  /** An edit that the list doesn't have yet */
  private var edit = Option.empty[Keyed[T]]
  private var lastKey = 0

  /** Takes note that the row at an index is about to be given a new value */
  def willReplace(index: Int, value: T): Unit =
    edit = rows.lift(index).map(_.copy(value = value))

  def of(values: List[T]): List[Keyed[T]] = {
    if (values != rows.map(_.value)) {
      val before = rows.map(row => edit.filter(_.key == row.key).getOrElse(row))
      edit = None
      rows = values.foldLeft((List.empty[Keyed[T]], before)) { case ((keyed, unused), value) =>
        unused.find(_.value == value) match {
          case Some(row) => (keyed :+ row, unused.filterNot(_.key == row.key))
          case None => (keyed :+ Keyed(newKey(), value), unused)
        }
      }._1
    }
    rows
  }

  private def newKey(): Int = {
    lastKey += 1
    lastKey
  }
}
