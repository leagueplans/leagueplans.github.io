package com.raquo.airstream

import com.leagueplans.uicommon.utils.airstream.ObservableOps.flatMapConcat
import com.raquo.airstream.core.{EventStream, Observer}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.util.{Failure, Success, Try, Using}

final class BufferedStreamTest extends AnyFreeSpec with Matchers {
  /** Work given to the stream, which finishes when it's told to */
  private final class Work {
    val started: mutable.ListBuffer[String] = mutable.ListBuffer.empty
    private val buses = mutable.Map.empty[String, EventBus[String]]

    def start(name: String): EventStream[String] = {
      started += name
      buses.getOrElseUpdate(name, EventBus[String]()).events
    }

    def finish(name: String): Unit = buses(name).emit(s"$name done")
    def fail(name: String): Unit = buses(name).emitTry(Failure(RuntimeException(name)))
  }

  private def test(f: (EventBus[String], Work, mutable.ListBuffer[Try[String]]) => Assertion): Assertion =
    Using(new ManualOwner) { owner =>
      val (requests, work, results) = (EventBus[String](), Work(), mutable.ListBuffer.empty[Try[String]])
      requests.events.flatMapConcat(work.start).addObserver(
        Observer.fromTry { case result => results += result }
      )(using owner)
      f(requests, work, results)
    }(using _.killSubscriptions()).get

  "BufferedStream" - {
    "starts each piece of work once the one before it has finished, in order" in test { (requests, work, results) =>
      List("a", "b", "c").foreach(requests.emit)
      work.started.toList shouldBe List("a")

      work.finish("a")
      work.started.toList shouldBe List("a", "b")

      requests.emit("d")
      work.finish("b")
      work.finish("c")
      work.finish("d")
      work.started.toList shouldBe List("a", "b", "c", "d")
      results.toList shouldBe List("a done", "b done", "c done", "d done").map(Success(_))
    }

    "carries on after work that fails" in test { (requests, work, results) =>
      List("a", "b").foreach(requests.emit)
      work.fail("a")
      work.finish("b")
      results.map(_.toOption).toList shouldBe List(None, Some("b done"))
    }

    "takes only the first result of each" in test { (requests, work, results) =>
      requests.emit("a")
      work.finish("a")
      work.finish("a")
      results.toList shouldBe List(Success("a done"))
    }
  }
}
