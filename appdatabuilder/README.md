# appdatabuilder

Turns the accepted items into the files that the app loads, once it has checked them.

The accepted items are in a repository of their own, [game-data](https://github.com/leagueplans/game-data). [`scrapeapplier`](../scrapeapplier)'s README says how they get there from the wiki.

## Running it

Every build of the app runs it. To run it by itself, from the repository's root:

```bash
sbt ui/gameData
```

It reads `items/` in the checkout of `game-data` beside this repository, or in the one named by `GAME_DATA_DIR`, if you've set it. It writes two files to `ui/target/game-data`:

- **`items.json`:** the items in the game.
- **`retiredItems.json`:** what became of the others, for plans that still use them.

The build adds `source.json`, which says which version of the data that was, and tells Vite where the icons are.

It's skipped if neither the accepted `items.json` nor the code has changed since it last ran. So it doesn't notice an icon that's gone missing until one of them does.

## Changing it

- **It never changes the accepted items.** Anything that does belongs in `scrapeapplier`.
- **If a check fails, the build stops,** and the error says what's wrong. The site is then left as it was, rather than published with broken items. The checks are the ones that `scrapeapplier` makes before accepting a scrape, along with two more: that no two items come from the same infobox on the wiki, and that no icon is missing.
- **`AppItems` decides what the app gets of each item.** The app reads the files with the models in [`common`](../common), so a new field has to be added there too.
