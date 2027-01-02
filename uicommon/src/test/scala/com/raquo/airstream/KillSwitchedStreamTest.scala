package com.raquo.airstream

import com.leagueplans.uicommon.utils.airstream.ObservableOps.withKillSwitch
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

final class KillSwitchedStreamTest extends AnyFreeSpec with Matchers {
  /** What's heard before the stream is killed, after it is, and after it's listened to again */
  private def heard(resetOnStop: Boolean): List[Int] = {
    val bus = EventBus[Int]()
    val stream = bus.events.withKillSwitch(resetOnStop)
    val values = mutable.ListBuffer.empty[Int]

    val owner = ManualOwner()
    stream.foreach(values += _)(using owner)
    bus.emit(1)
    stream.killSwitch.kill()
    bus.emit(2)
    owner.killSubscriptions()

    val later = ManualOwner()
    stream.foreach(values += _)(using later)
    bus.emit(3)
    later.killSubscriptions()
    values.toList
  }

  "KillSwitchedStream" - {
    "stays silent once it's killed" in {
      heard(resetOnStop = false) shouldBe List(1)
    }

    "can start again once nothing's listening, if it's told to" in {
      heard(resetOnStop = true) shouldBe List(1, 3)
    }
  }
}
