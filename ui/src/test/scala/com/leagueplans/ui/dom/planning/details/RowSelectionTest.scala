package com.leagueplans.ui.dom.planning.details

import com.leagueplans.ui.dom.planning.details.RowSelection.{Command, Kind, Row}
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

final class RowSelectionTest extends AnyFreeSpec with Matchers {
  "RowSelection" - {
    "shows the row that was selected last" in {
      val selection = RowSelection()
      selection.isSelected shouldBe false

      selection.select(Some(Row(Kind.Effects, 1)))
      selection.select(Some(Row(Kind.Requirements, 0)))
      selection.selected.now() shouldBe Some(Row(Kind.Requirements, 0))
      selection.isSelected shouldBe true

      selection.select(None)
      selection.selected.now() shouldBe None
      selection.isSelected shouldBe false
    }

    "sends commands only while a row is selected, and says whether it did" in {
      val owner = new ManualOwner
      val selection = RowSelection()
      val received = mutable.ListBuffer.empty[Command]
      selection.commands.foreach(received += _)(using owner)

      selection.send(Command.Delete) shouldBe false
      selection.select(Some(Row(Kind.Effects, 0)))
      selection.send(Command.EditAmount) shouldBe true
      owner.killSubscriptions()

      received.toList shouldBe List(Command.EditAmount)
    }
  }
}
