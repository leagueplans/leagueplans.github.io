import { defineConfig } from "vite";
import { cpSync, createReadStream, readFileSync, statSync } from "fs";
import { extname, resolve, sep } from "path";
import { linkOutputDir, uicommonAliases } from "../vite.shared.js";

// The map's tiles are published from their own repository, at /map-tiles on the live site.
// In development they come from there too, unless MAP_TILES_DIR names a local render, such as
// the docs folder of a map-tiles checkout, to try out a change to the renderer.
const mapTilesDir = process.env.MAP_TILES_DIR && resolve(process.env.MAP_TILES_DIR);

const localMapTiles = {
  name: "local-map-tiles",
  configureServer(server) {
    server.middlewares.use("/map-tiles", serveFiles(() => mapTilesDir));
  }
};

// Where `sbt ui/gameData` puts the item data that it works out from a checkout of the game-data
// repository. Linking the app runs it. The icons stay in the checkout, which source.json names.
const gameDataDir = resolve(import.meta.dirname, "target/game-data");
const gameDataSource = () => JSON.parse(readFileSync(resolve(gameDataDir, "source.json"), "utf-8"));
const itemIconsDir = () => resolve(gameDataSource().directory, "items/icons");

const gameData = {
  name: "game-data",
  configureServer(server) {
    server.middlewares.use("/assets/images/items", serveFiles(itemIconsDir));
  },
  // Records which data the site was built from
  generateBundle() {
    const { commit, date } = gameDataSource();
    this.info(`The game data is from ${date} (commit ${commit})`);
    this.emitFile({ type: "asset", fileName: "game-data.json", source: JSON.stringify({ commit, date }) });
  },
  writeBundle({ dir }) {
    cpSync(itemIconsDir(), resolve(dir, "assets/images/items"), { recursive: true });
  }
};

const servedTypes = { ".png": "image/png", ".json": "application/json" };

/** Serves the files in a directory, which is looked up for each request. */
function serveFiles(directory) {
  return (req, res) => {
    const file = findFile(directory, decodeURIComponent(req.url.split("?")[0]));
    const type = file && servedTypes[extname(file)];
    if (!type) {
      res.statusCode = 404;
      res.end();
    } else {
      res.setHeader("Content-Type", type);
      createReadStream(file).pipe(res);
    }
  };
}

function findFile(directory, path) {
  try {
    const root = directory();
    const file = resolve(root, "." + path);
    return file.startsWith(root + sep) && statSync(file).isFile() ? file : undefined;
  } catch {
    return undefined;
  }
}

export default defineConfig(({ command }) => ({
  root: "src/main/web",
  plugins: mapTilesDir ? [gameData, localMapTiles] : [gameData],
  publicDir: "dynamic",
  resolve: {
    alias: [
      ...uicommonAliases(),
      { find: "@gameData", replacement: gameDataDir },
      { find: "@linkOutputDir", replacement: linkOutputDir("ui", command) }
    ]
  },
  json: { stringify: true },
  worker: { format: "es" },
  server: {
    port: 5173,
    strictPort: true,
    // Watching the ~17k item images costs about 30 seconds of blocked startup on Windows,
    // as chokidar opens a watcher per file. Images added while the server is running,
    // such as by scrapereviewer, are not served until it restarts.
    watch: { ignored: ["**/dynamic/assets/images/items/**"] },
    proxy: mapTilesDir ? {} : {
      "/map-tiles": { target: "https://www.leagueplans.com", changeOrigin: true }
    }
  },
  preview: { port: 5173, strictPort: true },
  build: { outDir: "../../../target/vite", emptyOutDir: true }
}));
