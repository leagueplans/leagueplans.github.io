# scrapeapplier

Decides what a scrape of the wiki does to the app's items, and checks that saved plans will still show the right ones.

The accepted items are in a repository of their own, [game-data](https://github.com/leagueplans/game-data), whose README describes its files. Only items are handled here: league tasks have [`taskimporter`](../taskimporter).

## From a scrape to the app

1. [`scraper`](../scraper) reads every item from the wiki, compares them with the accepted ones, and writes the differences to a **changeset** in the `game-data` checkout's `tmp`, along with any new icons.
2. `scrapeapplier` applies what it can be sure of to the accepted items, and leaves the rest as a smaller changeset.
3. If anything was left, someone settles it in [`scrapereviewer`](../scrapereviewer), a page that uses the code here to apply their answers.
4. The changed items are merged into `game-data` with a pull request.
5. Building the app turns the accepted items into the files that it loads, with [`appdatabuilder`](../appdatabuilder).

A workflow in `game-data` does the first two steps each week, opens the pull request, and attaches anything that was left for a person. Merging the pull request publishes the site with the new items.

## Running it

Run this from the repository's root, with a checkout of `game-data` beside this repository. It applies the changeset in the checkout's `tmp`:

```bash
sbt "scrapeapplierJVM/run ../game-data"
```

In the checkout, it reads `items/`, and `tmp/dump/`, which holds the changeset and the new icons. It writes:

- **`items/`:** the accepted items and their icons.
- **`tmp/item-changes.md`:** what changed, and what was left.
- **`tmp/dump/`:** the changeset is renamed to `changeset.applied.json`, and what was left becomes the new `changeset.json`.

If a check fails, it writes no items, and the error says what's wrong.

## What it applies without a person

- **New items, changed details, and new icons** are accepted, apart from those below.
- **An item whose page has gone** keeps its place, unless it has certainly moved to another page: exactly one item that went and one that's new have the same game ID, nothing else has it, and none of the scrape's requests failed.
- **A new item that resembles one whose page has gone,** or whose page couldn't be read, is left out, as it may be the same item.
- **A change to an item's game ID** is held back if another item has taken the old one or had the new one, as the page may now be for a different item.
- **If any of the scrape's requests failed,** new items are left out, and so is any change to a game ID that an item already had.

It never retires an item. Only a person can say that one has left the game, or was merged into another.

## Changing it

- **An item's ID must never come to mean another item.** Saved plans refer to items by ID alone. `ApplyPreview` checks the result for that before anything is written, whatever the code before it did, so a new way of giving out or moving IDs needs a check there.
- **`shared` can't touch files,** as it also runs in the browser, for `scrapereviewer`. It works out what to write. `jvm` does the reading and writing for the command, and `scrapereviewer` has its own code for that, so a change to what's written has to be made in both.
- **The accepted items are written after the icons,** so that a run that fails partway can be repeated.
- **Each item has a line of its own in the files,** so that a pull request shows which ones changed. `LinePerEntryPrinter` does that.
- **A change here can stop the site from building,** as the app's build makes the same checks, through `appdatabuilder`.
