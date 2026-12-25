package com.leagueplans.shareworker

import com.leagueplans.planformat.ByteStream
import org.scalajs.dom.{HttpMethod, ReadableStream, Request, Response, ResponseInit, URL}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.typedarray.Uint8Array

object ShareService {
  /** Where the page puts the token it got from Turnstile */
  val turnstileHeader = "X-Turnstile-Token"
}

/** Handles requests to share a plan, and to stop sharing one.
  *
  * Reading a shared plan doesn't go through here: the store's files are served as they are.
  *
  * @param siteURL where the app is, without a slash at the end
  * @param plansURL where the store's files are served from, without a slash at the end
  */
final class ShareService(
  store: PlanStore,
  turnstile: Turnstile,
  cache: EdgeCache,
  siteURL: String,
  plansURL: String
)(using ExecutionContext) {
  import ShareService.*

  def handle(request: Request): Future[Response] =
    (request.method, new URL(request.url).pathname) match {
      case (HttpMethod.POST, "/api/plans") => share(request)
      case (HttpMethod.DELETE, s"/api/plans/$rawID") => stopSharing(request, rawID)
      case (_, "/api/plans" | s"/api/plans/$_") => failure(405, "Not supported")
      case _ => failure(404, "Not found")
    }

  private def share(request: Request): Future[Response] =
    header(request, turnstileHeader) match {
      case None => failure(403, "The check that you're a person is missing")
      case Some(token) =>
        turnstile.isPerson(token).flatMap {
          case false => failure(403, "The check that you're a person failed")
          case true => readPlan(request).flatMap {
            case Left(SharedPlan.Rejection.TooLarge) => failure(413, "The plan is too large to share")
            case Left(SharedPlan.Rejection.NotAPlan) => failure(400, "This isn't a plan, or it's damaged")
            case Right(plan) => save(plan)
          }
        }
    }

  private def readPlan(request: Request): Future[Either[SharedPlan.Rejection, SharedPlan]] =
    // The façade leaves out the body, which is null if there isn't one
    Option(request.asInstanceOf[js.Dynamic].body.asInstanceOf[ReadableStream[Uint8Array]]) match {
      case None => Future.successful(Left(SharedPlan.Rejection.NotAPlan))
      case Some(body) =>
        ByteStream
          .readAll(body, SharedPlan.maxFileBytes)
          .flatMap(SharedPlan.from)
          .recover { case _: ByteStream.TooLong => Left(SharedPlan.Rejection.TooLarge) }
    }

  private def save(plan: SharedPlan): Future[Response] = {
    val owner = OwnerToken.random()
    for {
      id <- unusedID()
      ownerHash <- owner.hash
      _ <- store.save(id, ownerHash, plan, PreviewPage(plan.metadata.name, s"$siteURL/?share=$id"))
    } yield json(201, js.Dynamic.literal(id = id: String, ownerToken = owner.asString, url = s"$plansURL/$id"))
  }

  private def unusedID(): Future[ShareID] = {
    val id = ShareID.random()
    store.owner(id).flatMap {
      case None => Future.successful(id)
      case Some(_) => unusedID()
    }
  }

  private def stopSharing(request: Request, rawID: String): Future[Response] =
    (ShareID.from(rawID), header(request, "Authorization").flatMap(OwnerToken.fromHeader)) match {
      case (None, _) => failure(404, "This plan isn't shared")
      case (_, None) => failure(401, "The token given when the plan was shared is missing")
      case (Some(id), Some(token)) =>
        store.owner(id).zip(token.hash).flatMap {
          case (None, _) => failure(404, "This plan isn't shared")
          case (Some(owner), hash) if owner != hash => failure(403, "This plan was shared by someone else")
          case (Some(owner), _) =>
            for {
              _ <- store.clear(id, owner)
              _ <- cache.purge(PlanStore.keys(id).map(key => s"$plansURL/$key"))
              _ <- store.delete(id)
            } yield new Response(null, new ResponseInit { status = 204 })
        }
    }

  private def header(request: Request, name: String): Option[String] =
    Option(request.headers.get(name))

  private def failure(code: Int, reason: String): Future[Response] =
    Future.successful(json(code, js.Dynamic.literal(error = reason)))

  private def json(code: Int, content: js.Object): Response =
    new Response(js.JSON.stringify(content), new ResponseInit {
      status = code
      headers = js.Dictionary("Content-Type" -> "application/json", "Cache-Control" -> "no-store")
    })
}
