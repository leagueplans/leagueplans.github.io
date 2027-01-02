# League plans

A route planner for Old School RuneScape, at [leagueplans.com](https://www.leagueplans.com). You write a route as a tree of steps, saying what each one gains, moves, or completes, and it works out your character at every point: items, levels, quests, diaries, and league tasks. It's made for leagues, Deadman events, and the main game. Plans are kept in your browser.

Found a bug, or have an idea? Open an [issue](https://github.com/leagueplans/leagueplans.github.io/issues).

## What's here

Only `ui`, and the projects it's built from, reach the site. The rest are tools for making its data.

| Folder | What it is |
|---|---|
| [`ui`](ui/README.md) | The app. It runs entirely in the browser |
| [`uicommon`](uicommon) | Components and browser wrappers shared by the app and the tools that run in a browser |
| [`common`](common) | Models of the game's data, such as items and skills, shared by nearly every project |
| [`codec`](codec/README.md) | The binary format that plans are saved in |
| [`planformat`](planformat) | A saved plan's name and date, and the versions of the format, apart from the app so that a server can read them |
| [`gamecache`](gamecache) | Downloads the game's own data files, called its cache, and reads the items in them, for `scraper` and `maprenderer` |
| [`scraper`](scraper) | Reads items, league tasks, skill icons, and the names of places from the [Old School RuneScape Wiki](https://oldschool.runescape.wiki), and fills in items from the game's cache |
| [`scrapereviewer`](scrapereviewer) | A page for reviewing what an item scrape changed, before any of it reaches the app |
| [`scrapeapplier`](scrapeapplier) | Works out what accepting those changes does to the items and their IDs |
| [`appdatabuilder`](appdatabuilder) | Turns the accepted items into the files that the app loads, as part of building it |
| [`taskimporter`](taskimporter) | A page for merging a new league's tasks into the app's |
| [`maprenderer`](maprenderer/README.md) | Renders map images from the game's cache, for the [map-tiles](https://github.com/leagueplans/map-tiles) repository |

The items and their icons are in a repository of their own, [game-data](https://github.com/leagueplans/game-data). The rest of the data that the app loads, such as quests and league tasks, is in [`ui/src/main/web/data`](ui/src/main/web/data).

## Running it

Install:

- [Node](https://nodejs.org), in the version that [`package.json`](package.json) gives under `devEngines`.
- Java, in the version in [`.java-version`](.java-version).
- [sbt](https://www.scala-sbt.org/download), which fetches Scala and everything else.

Run every command from this folder. First, fetch the JavaScript packages, and clone the items beside this repository:

```bash
npm install
git clone https://github.com/leagueplans/game-data.git ../game-data
```

If you keep the items elsewhere, set `GAME_DATA_DIR` to their folder. The build uses that checkout as it is, so pull it from time to time.

Then keep two terminals open. The first compiles the Scala each time a file is saved, and the second serves the app at `http://localhost:5173`. Keep the quotes, as some shells, such as a Mac's, give `~` a meaning of its own:

```bash
sbt "~ui/fastLinkJS"
```

```bash
npm run dev
```

The two tools with pages work the same way: `sbt "~taskimporter/fastLinkJS"` with `npm run taskimporter`, on port 5175, and `sbt "~scrapereviewer/fastLinkJS"` with `npm run scrapereviewer`, on port 5174.

## Testing

```bash
sbt test
```

That tests every project, and needs the setup above. To test one, name it, as in `sbt ui/test`. `codec`, `common`, and `scrapeapplier` are built for both the JVM and the browser, so their names have a suffix: `sbt commonJVM/test` or `sbt commonJS/test`. To run a single class:

```bash
sbt "ui/testOnly com.leagueplans.ui.model.plan.EffectTest"
```

## Building and publishing

```bash
npm run build
```

This runs sbt itself, and writes the finished site to `ui/target/vite`. `npm run preview` then serves it.

The [Publish](.github/workflows/publish.yml) workflow builds the site when a change to it reaches `main`, and deploys it to GitHub Pages.

While a pull request has the `preview` label, the [Preview](.github/workflows/preview.yml) workflow keeps its version of the site at an address of its own, which only the maintainer can open, and comments with a link. The scripts it uses are in `pr-previews`.

## Attribution

Created using intellectual property belonging to Jagex Limited under the terms of Jagex's [Fan Content Policy](https://legal.jagex.com/docs/policies/fan-content-policy). This content is not endorsed by or affiliated with Jagex.

Game data is sourced from the [Old School RuneScape Wiki](https://oldschool.runescape.wiki), licensed under [CC BY-NC-SA 3.0](https://creativecommons.org/licenses/by-nc-sa/3.0/).

The [organisation's profile](https://github.com/leagueplans) thanks the projects and people this one relies on.
