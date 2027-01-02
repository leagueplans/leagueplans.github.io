# gamecache

Downloads the game's cache, which is the data files that its client runs from, and reads the items in it. It's a library for two of the tools: [`scraper`](../scraper) fills in items from it, and [`maprenderer`](../maprenderer/README.md) draws the map from the whole cache.

Caches come from the [OpenRS2 archive](https://archive.openrs2.org), which has a new one within hours of each game update. They're read with RuneLite's [cache library](https://github.com/runelite/runelite/tree/master/cache).

- **`CacheArchive`** finds the newest cache of the live game, and downloads files from it, with limits on their size and time. It tries three times.
- **`GameItems`** reads every item. It needs only two files, 0.7 MB in all, rather than the whole cache, which is over 200 MB.

## Changing it

- **The library's version is pinned in `build.sbt`,** for both tools at once. A game update can change the cache's format, so a new cache can need a newer version. `maprenderer`'s README says how to change it.
- **The library doesn't fail on item data that it doesn't know.** It logs a warning, and can misread what follows. So `GameItems` checks that nearly every item with a noted form matches its note, and fails if not. If that happens, try the library's latest version. A field whose meaning changed would pass the check, so look over the changes that a scrape proposes after updating it.
- **An item can take fields from others.** A note, for example, has no name of its own in the cache, and `GameItems` fills it in as the game does.

## Testing

From the repository's root, run `sbt gamecache/test`. The tests write small caches of their own, so they download nothing.
