# maprenderer

Renders the images for the app's map from the Old School RuneScape game cache, into a checkout of the [map-tiles](https://github.com/leagueplans/map-tiles) repository. GitHub Pages serves that repository at `https://map.leagueplans.com/`, and the app's map loads its images from there.

Some terms used below. A game tile is one square of the game world, and a region is a square of 64 × 64 game tiles, which the community has taken to calling chunks. The game's world has four planes, numbered 0 for the ground floor up to 3. **The world** is every region on every plane, each where it sits in the game's own coordinates. **A game map** is one of the maps that the game's own world map lets players choose between, such as the surface, a dungeon or a city. The game builds each one from pieces of the world, laid out in coordinates of the map's own.

## Updates

The map-tiles repository's [Update the map](https://github.com/leagueplans/map-tiles/blob/main/.github/workflows/update-map.yml) workflow runs the renderer every Thursday, which is typically after the game's weekly update, and opens a pull request if anything changed. Merging the pull request publishes the render. Responses are cached for up to four hours, so changes can take that long to appear.

## Rendering by hand

To try a change to the renderer, render into the `docs` folder of a map-tiles checkout. A full render takes 15 to 20 minutes.

```bash
sbt "maprenderer/run --latest <download directory> <map-tiles checkout>/docs [<results directory>]"
```

`--latest` downloads the newest cache of the live game from the [OpenRS2 archive](https://archive.openrs2.org/caches) into the download directory first. To render a cache that's already on disk, give the folder holding its `main_file_cache.dat2` in place of `--latest <download directory>`.

The results directory is optional. If it's given, the renderer writes three files there: `report.md`, which says in Markdown what changed; `overview.png`, which shows the world with the regions that changed highlighted, in one panel per plane that changed; and `commit-message.txt`, a commit message for publishing the render, whose title names the cache.

To see the render in the app, start the app's dev server as [ui/README.md](../ui/README.md) describes, with `MAP_TILES_DIR` set to the same `docs` folder. Without it, the dev server loads the published images.

The renderer draws into a temporary folder beside the output folder, then compares the two. It writes only the tiles whose pixels changed, so the repository only changes when the map does. It deletes tiles that are no longer drawn, and the folders of game maps that no longer exist, replaces the JSON files, and leaves anything else in the output folder, such as `.nojekyll`, alone.

If a render has more than 5% fewer world tiles than the output folder, the report opens with a warning, because a cache that the library can't fully read tends to produce a partial render. The overview fills the regions that would be removed in red.

## The cache library

The renderer reads the cache with RuneLite's [cache library](https://github.com/runelite/runelite/tree/master/cache), whose version is pinned in `build.sbt`, under [`gamecache`](../gamecache). That project also chooses and downloads the cache, and the item scraper uses it too. Game updates can change the cache's format, so a new cache can need a newer version of the library. If a render fails, or its images look wrong, try the library's latest version.

To change the version, edit `build.sbt`, run `sbt gamecache/test maprenderer/test scraper/test`, then render and look over the result as above. The tests cover the zoom levels, the indexes, reading places and the game maps' data, building the game maps' tiles, unpacking a cache, publishing, the report and the overview. They don't cover drawing regions from the cache, so look at the render itself.

Three parts of the renderer work around the library:

- The library doesn't read the data that says which game tiles each game map shows, the cache's world map geography, so `GameMapGeography` reads it, as the game's client does. If an update changes that data's format, the render logs the parts it couldn't read, and draws those parts of the maps in full, including any edges of neighbouring areas that the game would leave out.
- `RegionRenderer` draws the map's icons by calling one of the library's private methods, `MapImageDumper.drawMapIcons`. The library's own drawing cuts off icons that cross a region's border, and draws the wrong part of an icon's image where it crosses a tile's west or north edge. If a new version renames or changes the method, the render fails before it draws any regions.
- The library skips regions whose data it can't read, without saying so. `RegionRenderer` loads those again, so that the render fails if one is damaged. It uses the library's private `RegionLoader.MAX_REGION` to find them.

## What it writes

- `<plane>/<zoom>/<x>_<y>.png`: the world's tiles. They're 256 × 256 px tiles in Leaflet's tile scheme, for a coordinate system in which one unit is one game tile. At zoom 2, each tile shows one region at 4 px per game tile, and each zoom below 2 halves the scale, down to zoom −3. `TileKey` has the arithmetic. A tile is only written if something is drawn on it.
- `index.json`: every world tile that's written. Most of the grid has nothing drawn on it, so without the index the app would request many tiles that don't exist.
- `places.json`: the place names on the game's world map, for the map's place search.
- `maps.json`: the game maps, each with its name, the pieces of the world it shows and where it shows them, and the entrances that the game links between maps.
- `maps/<id>/`: the tiles of each game map, the surface's included, laid out like the world's but in that map's coordinates, with an `index.json` of their own. The renderer copies them, piece by piece, from the world's tiles at zoom 2, so they cost little to draw. A region often holds more than a game map shows, such as the edge of a neighbouring dungeon, so the copies are then cleared of the game tiles that the game's own map data says the map doesn't show. Game tiles within two of one that the map shows are kept, so that icons near a map's edge aren't cut off.
- `unmapped/`: the parts of the world that no game map shows, such as instances, in the game's own coordinates, with an `index.json` of their own. The app shows them as the map called Elsewhere.

These are published formats: the app reads them, and it's deployed separately from the images. Add fields to the JSON files rather than renaming or removing them, and keep each tile's path a function of its coordinates alone: the game's for the world and `unmapped/`, and the map's own for a game map. The formats are defined once, in `common` (`TileKey`, `TileIndex`, `Place` and `GameMaps`), which the renderer and the app share.
