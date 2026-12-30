package com.leagueplans.ui.dom

import com.raquo.airstream.core.Signal
import io.circe.Decoder
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

/** The pull request that a preview shows, and the commit it was built from */
final case class PullRequest(number: Int, commit: String) {
  def url: String =
    s"https://github.com/leagueplans/leagueplans.github.io/pull/$number"

  def shortCommit: String =
    commit.take(9)

  /** The page's title, starting with what tells previews' tabs apart when there's little room */
  def titled(title: String): String =
    s"#$number · $shortCommit · $title"
}

object PullRequest {
  given Decoder[PullRequest] = Decoder.forProduct2("number", "commit")(PullRequest.apply)

  /** The pull request that this page shows, if it's a preview. Previews are published with a file that
    * says, which nothing else has, so only they ask for it. */
  lazy val previewed: Signal[Option[PullRequest]] =
    if (Environment.current == Environment.Preview)
      Signal.fromFuture(FetchJson("/preview.json")).map(_.flatten.flatMap(_.as[PullRequest].toOption))
    else
      Signal.fromValue(None)
}
