# maprender

Renders the map's tiles from the Old School RuneScape game cache, for the [map-tiles](https://github.com/leagueplans/map-tiles) repository. GitHub Pages serves that repository at `https://map.leagueplans.com/`, and the app's map loads its tiles from there.

## Updates

The map-tiles repository's [Update the map](https://github.com/leagueplans/map-tiles/blob/main/.github/workflows/update-map.yml) workflow runs the renderer every Thursday, after the game's weekly update, and opens a pull request with whatever changed. The pull request's description is the render's report, with a link to its overview, and its title and commit name the cache it was rendered from. Merging it publishes the tiles. Responses are cached for up to four hours, so changed tiles can take that long to appear.

## Rendering by hand

To try a change to the renderer, render into the `docs` folder of a map-tiles checkout. It takes around 20 minutes.

```bash
sbt "mapRenderer/run --latest <download directory> <map-tiles checkout>/docs [<results directory>]"
```

`--latest` downloads the newest live cache from the [OpenRS2 archive](https://archive.openrs2.org/caches) into the download directory first. To render a cache already on disk, give its directory instead, the folder holding `main_file_cache.dat2`: `sbt "mapRenderer/run <cache directory> <map-tiles checkout>/docs"`. The results directory gets `report.md`, which says in Markdown what changed; `overview.png`, the whole map with the regions that changed highlighted, one panel per plane with changes; and `commit-message.txt`, a commit message for publishing the render, whose title names the cache. Without a results directory, none of them is written.

Check the tiles in the app by starting its dev server as in [ui/README.md](../ui/README.md), with `MAP_TILES_DIR` set to the same `docs` folder. Without it, the dev server loads tiles from the live site.

The render is written to a temporary folder beside the output directory, then compared with what's there. Only tiles whose pixels changed are written, so the repository only changes when the map does. Tiles that no longer exist are deleted, `index.json` and `places.json` are replaced, and other files, such as `.nojekyll`, are left alone. If a render has more than 5% fewer tiles than the output, the report opens with a warning, since that is what a cache the library can't fully read looks like. The removed regions are filled red in the overview.

## The cache library

The renderer uses RuneLite's [cache library](https://github.com/runelite/runelite/tree/master/cache), pinned in `build.sbt`. Game updates can change the cache's format, so a new cache may need a newer version. If a render fails, or its tiles look wrong, try the latest version of the library.

To bump the library, change its version in `build.sbt`, run `sbt mapRenderer/test`, then render and look over the result as above. The tests cover the zoom pyramid, the index, reading places and the game's map data, choosing a cache, publishing, the report and the overview, but not drawing the map. The library doesn't read the game's map data, so `GameMapGeography` does, following the game's client. If an update changes that data's format, the render logs which display squares it couldn't read, and the maps are drawn whole there, edges of their neighbours and all. The renderer calls one of the library's private methods, `MapImageDumper.drawMapIcons`, to draw the map's icons itself, so that icons crossing a region's border are whole on both sides, and aren't drawn from the wrong end of their sprite where they cross a tile's west or north edge, as the library would (see `RegionRenderer`). If a new version renames or changes it, the render fails on the first region it draws.

## What it writes

- `<plane>/<zoom>/<x>_<y>.png`: 256 px tiles in Leaflet's tile scheme, with one map unit per game tile. At zoom 2 a tile is one region at 4 px per game tile, and each zoom below halves the scale, down to -3. `TileKey` has the arithmetic. Only tiles with something on them are written.
- `index.json`: every tile that exists, so the map never requests a missing one.
- `places.json`: the place names on the game's world map, for the map's labels and place search.
- `maps.json`: the game's own world maps (the surface, dungeons, cities and so on), each with the pieces of the world it shows and where it shows them, and the entrances the game links between maps.
- `maps/<id>/`: each game map's own tiles, the surface's included, laid out like the world's, with an `index.json` of their own. They're copied from the world's tiles at zoom 2 to where the map shows each piece, so they cost little to draw. The world's regions hold more than the maps show, such as the edge of a neighbouring dungeon, so each map's tiles are then cleared of what the game's own map data, in the cache's world map geography, says the map doesn't draw. A cleared tile within two tiles of one that's drawn is kept, so that icons near a map's edge aren't cut off.
- `unmapped/`: what none of the game maps show, such as instances, in the world's own layout, with an `index.json` of its own. The app shows it as the map called Elsewhere.

The app reads all of these, and it is deployed separately from the tiles, so these layouts are published formats. Add fields to the JSON files rather than renaming or removing them, and keep each tile's path a function of game coordinates alone, or for a game map's tiles, of that map's coordinates. The formats are defined once, in `common` (`TileKey`, `TileIndex`, `Place` and `GameMaps`), which the renderer and the app share. The report counts the game maps' changed tiles, but the overview shows only the world's.
