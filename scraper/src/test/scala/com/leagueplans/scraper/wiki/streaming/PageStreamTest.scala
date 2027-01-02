package com.leagueplans.scraper.wiki.streaming

import com.leagueplans.scraper.wiki.model.PageDescriptor
import io.circe.Json
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import zio.stream.ZStream
import zio.{Runtime, Unsafe, ZIO}

final class PageStreamTest extends AnyFreeSpec with Matchers {
  private def page(id: Int): PageDescriptor =
    PageDescriptor(Json.fromInt(id).as[PageDescriptor.ID].toOption.get, PageDescriptor.Name.Other(s"Page $id"))

  private val pages: PageStream[Int] =
    ZStream(1, 2, 3).map(i => Right((page(i), i)))

  /** Runs a stream whose second page has a problem, which only that page should fail for */
  private def test(stream: PageStream[Int]): Assertion = {
    val (errors, results) =
      Unsafe.unsafely(Runtime.default.unsafe.run(stream.pageRun).getOrThrowFiberFailure())
    errors.map(_._1).toList shouldBe List(page(2))
    results.toList shouldBe List((page(1), 10), (page(3), 30))
  }

  "PageStream" - {
    "carries on past a page whose" - {
      "result is a failure" in test(
        pages.pageMapEither(i => if (i == 2) Left(RuntimeException("Bad page")) else Right(i * 10))
      )

      "handling throws" in {
        test(pages.pageMapEither(i => if (i == 2) throw RuntimeException("Bad page") else Right(i * 10)))
        test(pages.pageMapZIO(i => if (i == 2) throw RuntimeException("Bad page") else ZIO.succeed(i * 10)))
        test(pages.pageMapZIOPar(n = 1)(i => if (i == 2) throw RuntimeException("Bad page") else ZIO.succeed(i * 10)))
      }
    }
  }
}
