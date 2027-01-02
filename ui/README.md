# ui

The app: the planner at [leagueplans.com](https://www.leagueplans.com), and the only project that's deployed. It's a single page, with no server behind it, and it keeps each player's plans in their browser.

It's written in [Scala](https://www.scala-lang.org), and [Scala.js](https://www.scala-js.org) compiles it to JavaScript. [Laminar](https://laminar.dev) draws the page and responds to input. [sbt](https://www.scala-sbt.org) builds the Scala, and [Vite](https://vite.dev) serves the result, or bundles it with the styles, images, and data for the site.

## Running it

The [repository's README](../README.md) says what to install, and how to run, test, and build the app. Every command runs from the repository's root, including npm's: the packages are shared by all the projects with pages, and `uicommon/package.json` declares most of them.

- **The dev server needs sbt beside it.** `npm run dev` serves whatever `sbt "~ui/fastLinkJS"` last compiled. It doesn't start sbt itself, because a second sbt can't start while another is still loading.
- **A production build runs sbt itself.** `npm run build` asks sbt for an optimised version, then writes the finished site to `ui/target/vite`. The code that calls sbt is in [`vite.shared.js`](../vite.shared.js), and is adapted from [an example](https://github.com/sjrd/scalajs-sbt-vite-laminar-chartjs-example) by [Sébastien Doeraene](https://github.com/sjrd), which his talk [Getting Started with Scala.js and Vite](https://www.youtube.com/watch?v=dv7fPmgFTNA) explains.

## Item data

The items come from a checkout of [game-data](https://github.com/leagueplans/game-data), beside this repository or wherever `GAME_DATA_DIR` says. Linking the app, for the dev server, the tests, or a production build, first runs `sbt ui/gameData`. That reads the items, refuses any that would break the app or saved plans, and writes what the app loads to `ui/target/game-data`. The icons are served from the checkout, and copied into a production build.

The checkout is used as it is, so pull it from time to time. The build says which commit it's on, and a production build records it in `game-data.json`.

[A workflow in game-data](https://github.com/leagueplans/game-data/blob/main/.github/workflows/update-items.yml) updates the items from the wiki every week. To do it yourself, run these from the repository's root, giving the path to the checkout:

```bash
sbt "scraper/run scraper=items full=true target-directory=../game-data/tmp original-items=../game-data/items/items.json"
sbt "scrapeapplierJVM/runMain com.leagueplans.scrapeapplier.items.Main ../game-data"
```

The first reads every item, which can send the wiki thousands of requests, so it needs `full=true`. To try the scraper on a few pages, replace that with their names, such as `pages=Coins|Logs`. It writes what changed to the checkout's `tmp`, which has to be deleted before the next scrape. The second applies what it can be sure of, and describes it in `tmp/item-changes.md`. If it leaves anything for a person to decide, run `npm run scrapereviewer`, with `sbt "~scrapereviewer/fastLinkJS"` alongside it, and pick the checkout there.

The other data files, such as quests and league tasks, are in [`src/main/web/data`](src/main/web/data).

## Licences

A production build writes the licences of the libraries it used to `licences.md`, which the footer links to. It finds the libraries itself: the npm packages from what went into the bundles, and the Scala ones from `sbt ui/scalaLibraries`, which lists what the app is linked with.

npm packages hold their licence, so they need nothing more. The Scala ones don't, so copies are in [`src/main/licences`](src/main/licences). After adding a Scala library, or if a new version adds another, the build fails until you do this:

1. Copy the licence from the library's repository, unchanged, into a folder there, along with its `NOTICE` file if it has one.
2. Add the library to the list in [`licences.js`](src/main/licences/licences.js).
