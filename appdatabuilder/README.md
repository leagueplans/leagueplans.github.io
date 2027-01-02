# appdatabuilder

Turns the accepted items, shops, and places into the files that the app loads, once it has checked them.

The accepted data is in a repository of its own, [game-data](https://github.com/leagueplans/game-data). [`scrapeapplier`](../scrapeapplier)'s README says how the items and shops get there from the wiki.

## Running it

Every build of the app runs it. To run it by itself, from the repository's root:

```bash
sbt ui/gameData
```

It reads `items/`, `shops/`, and `places/` in the checkout of `game-data` beside this repository, or in the one named by `GAME_DATA_DIR`, if you've set it. It writes four files to `ui/target/game-data`:

- **`items.json`:** the items in the game.
- **`retiredItems.json`:** what became of the others, for plans that still use them.
- **`shops.json`:** the shops, and what replaced those that have gone.
- **`wikiPlaces.json`:** places from the wiki, for the map's search. They only have to be readable, as nothing refers to them.

The build adds `source.json`, which says which version of the data that was, and tells Vite where the icons are.

It's skipped if neither the code nor the accepted `items.json`, `shops.json`, and `places.json` have changed since it last ran. So it doesn't notice an icon that's gone missing until one of them does.

## Changing it

- **It never changes the accepted items.** Anything that does belongs in `scrapeapplier`.
- **If a check fails, the build stops,** and the error says what's wrong. The site is then left as it was, rather than published with broken items. The checks are the ones that `scrapeapplier` makes before accepting a scrape, along with two more: that no two items come from the same infobox on the wiki, and that no icon is missing.
- **`AppShops` brings shops into line with the items.** Someone can retire an item without scraping the shops again. A shop then sells whatever the item was merged into, or no longer sells it. A price in an item that has gone stops the build, as it takes a person to say what the price is now.
- **`AppItems` decides what the app gets of each item.** The app reads the files with the models in [`common`](../common), so a new field has to be added there too.
