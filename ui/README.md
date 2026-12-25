# ui
This project uses
- [Scala](https://www.scala-lang.org/), as the language of choice.
- [Scala.js](https://www.scala-js.org/), for transpiling our Scala code into Javascript.
- [Laminar](https://laminar.dev/), as the core UI framework for constructing the DOM and responding to user input.
- [sbt](https://www.scala-sbt.org/), for building the Scala half of the project, which will produce Javascript modules.
- [npm](https://www.npmjs.com/), for Javascript dependency management.
- [Vite](https://vitejs.dev/), for building the final project.

## Development
### Setup
- Install npm & sbt. You may need to take additional steps (like adding the location of their scripts to your `PATH`) in order to run these commands from the local directory.
- Run `npm install` from this directory. This will download the Javascript dependencies defined in [`package.json`](package.json).
- Clone [game-data](https://github.com/leagueplans/game-data) beside this repository. The items come from there. If you keep it elsewhere, set the `GAME_DATA_DIR` environment variable to its path.

### Item data
Linking the app, for the dev server, the tests, or a production build, first runs `sbt ui/gameData`. That reads the items from the `game-data` checkout, refuses any that would break the app or saved plans, and writes what the app loads to [`target/game-data`](target/game-data). The icons are served from the checkout, and copied into a production build.

The checkout is used as it is, so pull it from time to time. The build says which commit it's on.

To update the items from the wiki, run these from the project root, giving the path to the checkout:

```bash
sbt "scraper/run scraper=items full=true target-directory=../game-data/tmp original-items=../game-data/items/items.json"
sbt "scrapeapplierJVM/run ../game-data"
```

The first reads every item, which can send the wiki thousands of requests, so it needs `full=true`. To try the scraper on a few pages, replace that with their names, such as `pages=Coins|Logs`. It writes what changed to the checkout's `tmp`, which has to be deleted before the next scrape. The second applies what it can be sure of, and describes it in `tmp/item-changes.md`. If it leaves anything for a person to decide, run `npm run scrapereviewer`, with `sbt ~scrapereviewer/fastLinkJS` alongside it, and pick the checkout there.

### Building
#### For local development 
Run `npm run dev` from this directory.

This will start up a local server for the project. It needs `sbt ~ui/fastLinkJS` running from the project root in a separate terminal, which compiles the Scala into the JavaScript the server serves. This will rerun the linking process every time a Scala file is saved, which allows the local server to detect when a change is made to a Scala file.

#### For production
Run `npm run build` from this directory.

This will produce an optimised bundle under [`target/vite`](target/vite) suitable for deployment. You can run `npm run preview` to start up a local server to preview this bundle.

#### Implementation
The npm commands above defer (via [`package.json`](package.json)) to Vite. Vite's build has been configured (via [`vite.config.js`](vite.config.js)) to trigger an sbt build first, which ensures that the produced bundles are up-to-date with the local repository. The dev server doesn't, as a second sbt can't start while another is still loading; it serves whatever `sbt ~ui/fastLinkJS` last linked instead. The configuration for this is a slightly modified version of the code demonstrated by [Sébastien Doeraene](https://github.com/sjrd) in his talk, [Getting Started with Scala.js and Vite](https://www.youtube.com/watch?v=dv7fPmgFTNA). The repository featured in his talk can be found [here](https://github.com/sjrd/scalajs-sbt-vite-laminar-chartjs-example).
