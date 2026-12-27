package com.leagueplans.ui.dom.planning.section

import com.raquo.airstream.core.Observer
import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.Var
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class SettingsSectionTest extends AnyFreeSpec with Matchers {
  "SettingsSection" - {
    "ignoringRepeats" - {
      "keeps a draft when the section is closed and opened again" in {
        val (name, draft) = (Var("Name"), Var(""))
        val observer = SettingsSection.ignoringRepeats(draft.writer)

        whileOpen(name, observer)(draft.set("Half typed"))
        whileOpen(name, observer)(())

        draft.now() shouldBe "Half typed"
      }

      "replaces a draft when the value changes while the section is open" in {
        val (name, draft) = (Var("Name"), Var(""))

        whileOpen(name, SettingsSection.ignoringRepeats(draft.writer)) {
          draft.now() shouldBe "Name"
          draft.set("Half typed")
          name.set("Renamed")
        }

        draft.now() shouldBe "Renamed"
      }

      "replaces a draft when the value changed while the section was closed" in {
        val (name, draft) = (Var("Name"), Var(""))
        val observer = SettingsSection.ignoringRepeats(draft.writer)

        whileOpen(name, observer)(draft.set("Half typed"))
        name.set("Renamed")
        whileOpen(name, observer)(())

        draft.now() shouldBe "Renamed"
      }
    }
  }

  /** Listens to the value while `f` runs, as a section does while it's open */
  private def whileOpen[T](value: Var[T], observer: Observer[T])(f: => Unit): Unit = {
    val owner = ManualOwner()
    value.signal.addObserver(observer)(using owner)
    f
    owner.killSubscriptions()
  }
}
