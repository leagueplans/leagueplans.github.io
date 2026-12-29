package com.leagueplans.scrapeapplier.items

import com.leagueplans.common.model.{InfoboxKey, Item, ItemChangeset, ItemData}

import java.nio.charset.StandardCharsets

/** Describes an automatic review in Markdown, for whoever decides whether to accept it. */
object AutomaticReviewReport {
  /** Keeps the report within the size GitHub allows a pull request's description, however much
    * a scrape changed. */
  private val listLimit = 100

  private val textLimit = 200

  private val markdownCharacters = "\\`*_{}[]<>&#|~".toSet
  private val urlCharacters = (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ "-_.~',:!").toSet

  def format(review: AutomaticReview, preview: ApplyPreview): String =
    List(
      Some(summary(review, preview)),
      section("Problems", "Nothing was applied, as it would have broken saved plans.", preview.problems.map(code)),
      section(
        "Failed requests",
        "Some pages may be missing from the scrape, and others may be in it that shouldn't be. So no removal was taken to be a page move, and nothing new was added.",
        review.changeset.failedRequests.map(code)
      ),
      section(
        "Removed from the wiki, and kept",
        "It isn't certain what became of these, so they were left as they were. Settle them in the review tool.",
        review.kept.map(link)
      ),
      section(
        "Additions held back",
        if (review.changeset.failedRequests.isEmpty)
          "These are new, but may be an item that was kept, that couldn't be read, or whose page was reused, under a new page. They weren't added."
        else
          "These are new, but weren't added, as some requests failed. The next scrape reports them again.",
        heldBackAdditions(review)
      ),
      section(
        "Modifications held back",
        "A game ID passed from one item to another, or may have, as some requests failed or a page couldn't be read. So these pages may now be for different items, and accepting that could swap items in saved plans. They were left as they were.",
        review.heldBackModifications.map(change => s"${describe(change)}${unreadablePage(review, change)}")
      ),
      section(
        "Couldn't be read",
        "The scraper couldn't read these items' pages, so they were left as they were.",
        review.changeset.withheld.map(link)
      ),
      section(
        "Moved to a new page",
        "Each keeps its ID, so check that both names are for the same item.",
        moves(review, preview)
      ),
      section("Added", "", added(review, preview)),
      section("Changed", "", review.changeset.modified.map(describe))
    ).flatten.mkString("", "\n\n", "\n")

  private def summary(review: AutomaticReview, preview: ApplyPreview): String =
    // Not a multi-line string, which would have whatever line endings Git checked this file out with
    List(
      "## Item changes",
      "| Added | Moved | Changed | Redrawn icons | Left for a person |",
      "|---|---|---|---|---|",
      s"| ${preview.newItems.size} | ${preview.moves.size} | ${preview.acceptedModifications} | ${preview.reimaged} | ${leftForPerson(review)} |"
    ).mkString("\n")

  private def leftForPerson(review: AutomaticReview): Int =
    review.kept.size + review.heldBackAdditions.size + review.heldBackModifications.size

  private def section(title: String, explanation: String, lines: List[String]): Option[String] =
    Option.when(lines.nonEmpty) {
      val listed = lines.take(listLimit).map(line => s"- $line")
      val unlisted = Option.when(lines.size > listLimit)(s"- and ${lines.size - listLimit} more")

      (List(s"### $title (${lines.size})", explanation).filter(_.nonEmpty).mkString("\n") ::
        (listed ++ unlisted).mkString("\n") ::
        Nil).mkString("\n\n")
    }

  private def heldBackAdditions(review: AutomaticReview): List[String] = {
    val reused = review.heldBackModifications.map(change => change.key -> change.original)
    val missing = (review.kept ++ review.changeset.withheld ++ reused).toMap
    review.heldBackAdditions.map { held =>
      val resembles = if (held.resembles.isEmpty) "" else s", which may be ${named(held.resembles, missing)}"
      s"${link(held.key, held.item)}$resembles"
    }
  }

  /** The page that may be the changed item's new one, if one with its old name couldn't be read */
  private def unreadablePage(review: AutomaticReview, change: ItemChangeset.Modified): String =
    review.changeset.unreadablePages.find(_.name == change.original.name).fold("")(page =>
      s". It may have moved to the page ${code(page.name)}, which couldn't be read"
    )

  private def moves(review: AutomaticReview, preview: ApplyPreview): List[String] = {
    val added = review.changeset.added.toMap
    val removed = review.changeset.removed.toMap

    preview.moves.flatMap(move =>
      for {
        from <- removed.get(move.from)
        to <- added.get(move.to)
      } yield s"${move.id: Int}: ${link(move.from, from)} → ${link(move.to, to)}"
    )
  }

  private def added(review: AutomaticReview, preview: ApplyPreview): List[String] = {
    val items = review.changeset.added.toMap
    preview.newItems.flatMap(added =>
      items.get(added.key).map(item => s"${added.id: Int}: ${link(added.key, item)}")
    )
  }

  private def describe(change: ItemChangeset.Modified): String = {
    def field(name: String, value: ItemData => String): Option[String] =
      Option.when(value(change.original) != value(change.updated))(
        s"$name ${code(value(change.original))} → ${code(value(change.updated))}"
      )

    val fields =
      List(
        field("name", _.name),
        field("examine", _.examine),
        field("game ID", _.gameID.fold("none")(_.toString)),
        field("bankable", item => bankable(item.bankable)),
        field("stackable", item => yesOrNo(item.stackable)),
        field("noteable", item => yesOrNo(item.noteable)),
        field("equipment slot", _.equipmentType.fold("none")(_.toString))
      ).flatten

    s"${link(change.key, change.updated)}: ${fields.mkString("; ")}"
  }

  private def bankable(value: Item.Bankable): String =
    value match {
      case Item.Bankable.Yes(stacks) => if (stacks) "yes, stacking" else "yes, not stacking"
      case Item.Bankable.No => "no"
    }

  private def yesOrNo(value: Boolean): String =
    if (value) "yes" else "no"

  private def named(keys: List[InfoboxKey], missing: Map[InfoboxKey, ItemData]): String =
    keys.flatMap(key => missing.get(key).map(link(key, _))).mkString(" or ")

  private def link(key: InfoboxKey, item: ItemData): String = {
    // Where a page has several versions of an infobox, the wiki shows the one that's named here
    val anchor = key.version.lastOption.fold("")(version => s"#${encode(version)}")
    s"[${escape(shorten(item.fullName(key)))}](https://oldschool.runescape.wiki/w/${encode(item.name)}$anchor)"
  }

  // Anyone can edit the wiki, so its text mustn't be able to mention people, or add links or
  // formatting of its own. GitHub ignores mentions in links and in code, which is where all of it
  // goes.

  private def escape(text: String): String =
    text.flatMap(char => if (markdownCharacters.contains(char)) s"\\$char" else char.toString)

  private def code(text: String): String = {
    val line = shorten(text)
    if (line.isEmpty) "(empty)" else s"`${line.replace('`', '\'')}`"
  }

  private def shorten(text: String): String = {
    val line = text.replaceAll("\\s+", " ").trim
    if (line.length > textLimit) s"${line.take(textLimit)}…" else line
  }

  /** The wiki's own links have underscores for spaces. Everything else that could end the link, or
    * change where it leads, is percent-encoded. */
  private def encode(text: String): String =
    text
      .trim
      .replace(' ', '_')
      .getBytes(StandardCharsets.UTF_8)
      .map(byte => if (urlCharacters.contains(byte.toChar)) byte.toChar.toString else f"%%${byte & 0xff}%02X")
      .mkString
}
