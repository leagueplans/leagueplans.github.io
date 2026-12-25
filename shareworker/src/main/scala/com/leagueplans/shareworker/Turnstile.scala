package com.leagueplans.shareworker

import org.scalajs.dom.{HttpMethod, RequestInit, URLSearchParams, fetch}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.thenable2future

/** Tells people from scripts, using a token that Cloudflare's Turnstile gives the page */
trait Turnstile {
  def isPerson(token: String): Future[Boolean]
}

object Turnstile {
  private val endpoint = "https://challenges.cloudflare.com/turnstile/v0/siteverify"

  final class Live(secret: String)(using ExecutionContext) extends Turnstile {
    def isPerson(token: String): Future[Boolean] = {
      val form = new URLSearchParams()
      form.set("secret", secret)
      form.set("response", token)

      for {
        response <- fetch(endpoint, new RequestInit {
          method = HttpMethod.POST
          body = form
        })
        answer <- response.json()
      } yield answer.asInstanceOf[Answer].success
    }
  }

  private trait Answer extends js.Object {
    val success: Boolean
  }
}
