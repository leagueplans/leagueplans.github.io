import { defineConfig } from "vite";
import { cpSync, createReadStream, readFileSync, statSync } from "fs";
import { extname, resolve, sep } from "path";
import { fileURLToPath } from "url";
import { linkOutputDir, uicommonAliases } from "../vite.shared.js";

// The map's tiles are published from their own repository, at map.leagueplans.com. In
// development the app asks for them at /map-tiles, which is proxied there, unless MAP_TILES_DIR
// names a local render to serve instead, such as the docs folder of a map-tiles checkout, to try
// out a change to the renderer.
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

// The font's licence asks to go wherever its files do
const fontLicence = {
  name: "font-licence",
  generateBundle() {
    const file = fileURLToPath(import.meta.resolve("@fontsource-variable/ibm-plex-sans/LICENSE"));
    this.emitFile({ type: "asset", fileName: "assets/ibm-plex-sans-licence.txt", source: readFileSync(file) });
  }
};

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
  plugins: [gameData, fontLicence, ...(mapTilesDir ? [localMapTiles] : [])],
  publicDir: "dynamic",
  resolve: {
    alias: [
      ...uicommonAliases(),
      { find: "@gameData", replacement: gameDataDir },
      { find: "@linkOutputDir", replacement: linkOutputDir("ui", command) }
    ]
  },
  json: { stringify: true },
  worker: {
    format: "es",
    // Keeps each worker in one file. A part split off to load later would import the worker's own
    // file, and Safari's engine then runs that file a second time, which loses the worker's state.
    rolldownOptions: { output: { codeSplitting: false } }
  },
  server: {
    port: 5173,
    strictPort: true,
    proxy: mapTilesDir ? {} : {
      "/map-tiles": {
        target: "https://map.leagueplans.com",
        changeOrigin: true,
        rewrite: path => path.replace(/^\/map-tiles/, ""),
        // The tiles' host turns away requests referred by other sites, which includes the
        // browser's localhost referrer, so the proxy drops it
        configure: proxy => proxy.on("proxyReq", request => request.removeHeader("referer"))
      }
    }
  },
  preview: { port: 5173, strictPort: true },
  build: { outDir: "../../../target/vite", emptyOutDir: true }
}));
