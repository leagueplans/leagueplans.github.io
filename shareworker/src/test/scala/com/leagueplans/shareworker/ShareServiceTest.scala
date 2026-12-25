package com.leagueplans.shareworker

import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.planformat.{ByteStream, PlanMetadata}
import org.scalajs.dom.{Blob, BodyInit, CompressionFormat, CompressionStream, HttpMethod, Request, RequestInit, Response}
import org.scalatest.Assertion
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.concurrent.JSExecutionContext
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.thenable2future
import scala.scalajs.js.typedarray.{AB2TA, Uint8Array}
import scala.util.Random

final class ShareServiceTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = JSExecutionContext.queue

  /** The app's PlanExport, as far as the Worker knows it */
  private final case class Export(metadata: PlanMetadata, settings: Int, steps: List[String])
  private given Encoder[Export] = Encoder.derived

  private val plan: Array[Byte] =
    Encoder.encode(Export(PlanMetadata("My <route>"), 1, List("Go to Varrock", "Buy a pickaxe"))).getBytes

  private def gzip(bytes: Array[Byte]): Future[Array[Byte]] =
    ByteStream.readAll(
      new Blob(js.Array(bytes.toTypedArray)).stream().pipeThrough[Uint8Array](new CompressionStream(CompressionFormat.gzip)),
      maxBytes = Int.MaxValue
    )

  private final class Fixture {
    val bucket: FakeBucket = FakeBucket()
    var purged: List[String] = List.empty
    var purgingWorks: Boolean = true

    private val service = ShareService(
      PlanStore.R2(bucket),
      turnstile = token => Future.successful(token == "person"),
      cache = urls =>
        if (purgingWorks) Future.successful(purged ++= urls)
        else Future.failed(RuntimeException("Purging failed")),
      siteURL = "https://site",
      plansURL = "https://plans"
    )

    def request(
      httpMethod: HttpMethod,
      path: String,
      requestHeaders: Map[String, String] = Map.empty,
      content: js.UndefOr[BodyInit] = js.undefined
    ): Future[Response] =
      service.handle(new Request(s"https://site$path", new RequestInit {
        method = httpMethod
        headers = js.Dictionary(requestHeaders.toSeq*)
        body = content
      }))

    def share(file: Array[Byte], turnstileToken: Option[String] = Some("person")): Future[Response] =
      request(
        HttpMethod.POST,
        "/api/plans",
        turnstileToken.map("X-Turnstile-Token" -> _).toMap,
        new Blob(js.Array(file.toTypedArray))
      )

    /** Shares the plan, and gives its ID and its owner's token */
    def sharePlan(): Future[(String, String)] =
      for {
        file <- gzip(plan)
        response <- share(file)
        answer <- response.json()
      } yield {
        response.status shouldEqual 201
        val fields = answer.asInstanceOf[js.Dictionary[String]]
        (fields("id"), fields("ownerToken"))
      }

    def stopSharing(id: String, token: String): Future[Response] =
      request(HttpMethod.DELETE, s"/api/plans/$id", Map("Authorization" -> s"Bearer $token"))
  }

  "ShareService" - {
    "sharing a plan" - {
      "should store its file and a preview page, and say where they are" in {
        val fixture = Fixture()
        for {
          file <- gzip(plan)
          response <- fixture.share(file)
          answer <- response.json().map(_.asInstanceOf[js.Dictionary[String]])
        } yield {
          response.status shouldEqual 201
          val id = answer("id")
          ShareID.from(id) shouldBe defined
          answer("url") shouldEqual s"https://plans/$id"

          fixture.bucket.files.keySet shouldEqual Set(id, s"$id.plan.gz")
          val stored = fixture.bucket.files(s"$id.plan.gz")
          stored.content shouldEqual file
          stored.http.get.contentDisposition.get shouldEqual "attachment"

          val preview = fixture.bucket.files(id).content.toString
          preview should include("OSRS plan: My &lt;route&gt;")
          preview should include(s"https://site/?share=$id")
        }
      }

      "shouldn't store the owner's token itself, as anyone can read what's stored" in {
        val fixture = Fixture()
        fixture.sharePlan().map { (_, token) =>
          token should have length 43
          fixture.bucket.files.values.foreach { file =>
            file.custom.values.foreach(_ shouldNot include(token))
            file.content.toString shouldNot include(token)
          }
          fixture.bucket.files.values.flatMap(_.custom.get("ownerTokenHash")).map(_.length) shouldEqual List(64)
        }
      }

      "should be refused, storing nothing, for" - {
        def test(file: Future[Array[Byte]], expectedStatus: Int, turnstileToken: Option[String] = Some("person")): Future[Assertion] = {
          val fixture = Fixture()
          file.flatMap(fixture.share(_, turnstileToken)).map { response =>
            response.status shouldEqual expectedStatus
            fixture.bucket.files shouldBe empty
          }
        }

        "a script" in test(gzip(plan), 403, turnstileToken = Some("script"))
        "a missing Turnstile token" in test(gzip(plan), 403, turnstileToken = None)
        "a plan that isn't gzipped" in test(Future.successful(plan), 400)
        "a gzipped file that isn't a plan" in test(gzip("Just some text".getBytes), 400)
        "a plan that's cut short before it's gzipped" in test(gzip(plan.init), 400)
        "a gzipped plan that's cut short" in test(gzip(plan).map(_.dropRight(10)), 400)
        "an empty file" in test(Future.successful(Array.empty), 400)
        "well-formed data without a plan's metadata" in test(gzip(Encoder.encode((1, 2)).getBytes), 400)
        "a file that's too large" in test(Future.successful(Random(1).nextBytes(SharedPlan.maxFileBytes + 1)), 413)
        "a small file that's too large once it's decompressed" in test(gzip(new Array[Byte](3 * 1024 * 1024)), 413)
      }

      "should be refused without a file" in {
        Fixture().request(HttpMethod.POST, "/api/plans", Map("X-Turnstile-Token" -> "person")).map(_.status shouldEqual 400)
      }
    }

    "stopping sharing" - {
      "should remove everything that was stored, and any copies of it" in {
        val fixture = Fixture()
        for {
          (id, token) <- fixture.sharePlan()
          response <- fixture.stopSharing(id, token)
        } yield {
          response.status shouldEqual 204
          fixture.bucket.files shouldBe empty
          fixture.purged.toSet shouldEqual Set(s"https://plans/$id", s"https://plans/$id.plan.gz")
        }
      }

      "should be refused with another plan's token" in {
        val fixture = Fixture()
        for {
          (id, _) <- fixture.sharePlan()
          (_, otherToken) <- fixture.sharePlan()
          response <- fixture.stopSharing(id, otherToken)
        } yield {
          response.status shouldEqual 403
          fixture.bucket.files should have size 4
        }
      }

      "should be refused without a token" in {
        val fixture = Fixture()
        for {
          (id, _) <- fixture.sharePlan()
          response <- fixture.request(HttpMethod.DELETE, s"/api/plans/$id")
        } yield {
          response.status shouldEqual 401
          fixture.bucket.files should have size 2
        }
      }

      "should say when the plan isn't shared" in {
        Fixture().stopSharing("coal.cake.cat.bowl", "token").map(_.status shouldEqual 404)
      }

      "should work when asked again, if copies couldn't be removed the first time" in {
        val fixture = Fixture()
        for {
          (id, token) <- fixture.sharePlan()
          _ = fixture.purgingWorks = false
          _ <- fixture.stopSharing(id, token).failed
          contentLeft = fixture.bucket.files.values.map(_.content).toList
          _ = fixture.purgingWorks = true
          response <- fixture.stopSharing(id, token)
        } yield {
          contentLeft shouldEqual List("")
          response.status shouldEqual 204
          fixture.bucket.files shouldBe empty
        }
      }
    }

    "should refuse anything else" in {
      val fixture = Fixture()
      for {
        read <- fixture.request(HttpMethod.GET, "/api/plans/coal.cake.cat.bowl")
        replace <- fixture.request(HttpMethod.PUT, "/api/plans/coal.cake.cat.bowl")
        elsewhere <- fixture.request(HttpMethod.POST, "/api/other")
      } yield {
        List(read.status, replace.status) shouldEqual List(405, 405)
        elsewhere.status shouldEqual 404
      }
    }
  }
}
