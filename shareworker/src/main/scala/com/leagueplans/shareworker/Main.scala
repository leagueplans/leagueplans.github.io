package com.leagueplans.shareworker

import com.leagueplans.shareworker.cloudflare.R2Bucket
import org.scalajs.dom.{Request, Response, ResponseInit, console}

import scala.concurrent.ExecutionContext
import scala.scalajs.concurrent.JSExecutionContext
import scala.scalajs.js
import scala.scalajs.js.JSConverters.JSRichFutureNonThenable
import scala.scalajs.js.annotation.JSExportTopLevel

object Main {
  private given ExecutionContext = JSExecutionContext.queue

  /** The Worker's settings, from `wrangler.jsonc`, and its secrets */
  trait Env extends js.Object {
    val PLANS: R2Bucket
    val SITE_URL: String
    val PLANS_URL: String
    val TURNSTILE_SECRET: String
    /** "true" when running locally, where nothing is cached, so there's nothing to purge */
    val LOCAL: js.UndefOr[String]
    val ZONE_ID: String
    val CACHE_PURGE_TOKEN: String
  }

  /** What Cloudflare runs. It looks for a `fetch` function in the module's default export. */
  @JSExportTopLevel("default")
  object Worker extends js.Object {
    def fetch(request: Request, env: Env): js.Promise[Response] =
      service(env).handle(request).recover { case error =>
        console.error(s"${request.method} failed: $error")
        new Response("Something went wrong", new ResponseInit { status = 500 })
      }.toJSPromise
  }

  private def service(env: Env): ShareService =
    ShareService(
      PlanStore.R2(env.PLANS),
      Turnstile.Live(env.TURNSTILE_SECRET),
      if (env.LOCAL.contains("true")) EdgeCache.None else EdgeCache.Live(env.ZONE_ID, env.CACHE_PURGE_TOKEN),
      siteURL = env.SITE_URL,
      plansURL = env.PLANS_URL
    )
}
