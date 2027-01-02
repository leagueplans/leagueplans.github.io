import sbt.*

import scala.sys.process.Process
import scala.util.Try

/** The checkout of the game-data repository, which the app's items, shops, and wiki's places come from */
object GameData {
  final case class Checkout(directory: File) {
    val items: File = directory / "items" / "items.json"
    val shops: File = directory / "shops" / "shops.json"
    val places: File = directory / "places" / "places.json"

    /** The commit it's on, and the day of that commit, if it's a checkout at all */
    def version: Option[(String, String)] =
      git(directory, "log", "-1", "--format=%H %cs").map(_.split(' ')).collect {
        case Array(commit, date) => (commit, date)
      }
  }

  /** `GAME_DATA_DIR` if it's set, which may be relative to the project's root. Otherwise
    * `game-data`, beside the main checkout of this repository, so that every worktree shares it. */
  def find(root: File): Checkout = {
    val directory =
      sys.env.get("GAME_DATA_DIR").filter(_.nonEmpty) match {
        case Some(path) => IO.resolve(root, file(path))
        case None => mainCheckout(root).getParentFile / "game-data"
      }

    val checkout = Checkout(directory)
    if (!directory.isDirectory)
      throw new MessageOnlyException(
        s"""There's no game data in $directory. To get it, run
           |  git clone https://github.com/leagueplans/game-data.git "$directory"
           |or set GAME_DATA_DIR to where you have it.""".stripMargin
      )
    for (required <- List(checkout.items, checkout.places) if !required.isFile)
      throw new MessageOnlyException(s"$directory has no ${required.getParentFile.getName}/${required.getName}. If it's a checkout of game-data, pull its latest commit.")
    checkout
  }

  private def mainCheckout(root: File): File =
    git(root, "rev-parse", "--path-format=absolute", "--git-common-dir").fold(root)(file(_).getParentFile)

  private def git(directory: File, args: String*): Option[String] =
    Try(Process("git" +: args, directory).!!.trim).toOption.filter(_.nonEmpty)
}
