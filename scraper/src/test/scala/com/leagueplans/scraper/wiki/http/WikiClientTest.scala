package com.leagueplans.scraper.wiki.http

import com.leagueplans.scraper.http.HTTPClient
import com.leagueplans.scraper.wiki.model.PageDescriptor.Name
import org.scalatest.{Assertion, BeforeAndAfterAll}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import zio.http.Header.UserAgent
import zio.http.URL
import zio.{Exit, Runtime, Schedule, Scope, Task, Unsafe}

import java.net.{InetAddress, ServerSocket, Socket}
import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.DurationInt
import scala.io.Source
import scala.util.Try

final class WikiClientTest extends AnyFreeSpec with Matchers with BeforeAndAfterAll {
  private def run[T](task: Task[T]): T =
    Unsafe.unsafely(Runtime.default.unsafe.run(task).getOrThrowFiberFailure())

  // Shared, as closing one takes a couple of seconds
  private lazy val scope = run(Scope.make)
  private lazy val httpClient =
    run(scope.extend(
      HTTPClient.make("test", connectionPoolSize = 1, idleTimeout = 5.seconds, maxRequestBurst = 10, rateLimitInterval = 1.milli)
    ))

  override protected def afterAll(): Unit = {
    run(scope.close(Exit.unit))
    super.afterAll()
  }

  private enum Reply {
    /** Closes the connection without answering */
    case HangUp
    case Status(line: String)
  }

  private val ok = Reply.Status("200 OK")

  /** Asks a server for an image, which answers each request with the next reply, and then with the last
    *
    * @return the outcome, and how many requests were made
    */
  private def fetchFrom(replies: Reply*): (Either[Throwable, Array[Byte]], Int) = {
    val server = ServerSocket(0, 50, InetAddress.getLoopbackAddress)
    val requests = AtomicInteger(0)
    val serving = Thread(() =>
      while (!server.isClosed)
        Try(server.accept()).foreach { socket =>
          try {
            readRequest(socket)
            answer(socket, replies(requests.getAndIncrement().min(replies.size - 1)))
          } finally socket.close()
        }
    )
    serving.setDaemon(true)
    serving.start()

    val client =
      WikiClient(
        httpClient,
        UserAgent(UserAgent.ProductOrComment.Product("test", version = None)),
        URL.decode(s"http://127.0.0.1:${server.getLocalPort}").toOption.get,
        pageLimit = 50,
        retrySchedule = Schedule.recurs(2).unit
      )
    try (run(client.fetchImage(Name.File("Logs", "png")).either), requests.get)
    finally server.close()
  }

  private def readRequest(socket: Socket): Unit =
    Source.fromInputStream(socket.getInputStream, "UTF-8").getLines().takeWhile(_.nonEmpty).foreach(_ => ())

  private def answer(socket: Socket, reply: Reply): Unit =
    reply match {
      case Reply.HangUp => ()
      case Reply.Status(line) =>
        socket.getOutputStream.write(
          s"HTTP/1.1 $line\r\nContent-Length: 4\r\nConnection: close\r\n\r\nlogs".getBytes(StandardCharsets.UTF_8)
        )
    }

  private def shouldSucceed(result: (Either[Throwable, Array[Byte]], Int), requests: Int): Assertion = {
    result._1.map(String(_, StandardCharsets.UTF_8)) shouldBe Right("logs")
    result._2 shouldBe requests
  }

  "WikiClient" - {
    "asks again when" - {
      "the wiki can't answer for now" in shouldSucceed(fetchFrom(Reply.Status("503 Service Unavailable"), ok), requests = 2)
      "it's asked too often" in shouldSucceed(fetchFrom(Reply.Status("429 Too Many Requests"), ok), requests = 2)
      "the connection is lost" in shouldSucceed(fetchFrom(Reply.HangUp, ok), requests = 2)
    }

    "gives up" - {
      "after the retries it's allowed" in {
        val (result, requests) = fetchFrom(Reply.HangUp)
        result.isLeft shouldBe true
        requests shouldBe 3
      }

      "at once when asking again wouldn't help" in {
        val (result, requests) = fetchFrom(Reply.Status("403 Forbidden"))
        result.isLeft shouldBe true
        requests shouldBe 1
      }
    }
  }
}
