# common

Models of the game's data that more than one project needs: items, skills, equipment slots, league tasks, grid tiles, the map's files, and the changes that a scrape finds. Each comes with whatever encodings it needs, in JSON for data files and in the [`codec`](../codec/README.md) format for saved plans.

It's built for both the JVM and the browser, as `commonJVM` and `commonJS`, and all its code is in `shared`. That lets the tools that write a file and the pages that read it use one definition, so the two can't disagree about its format.

Something belongs here if both sides need it, or if two tools do. What only the app needs, such as plans, steps, and players, belongs in `ui`. Browser code belongs in `uicommon`.

## Before changing a model

These types describe files and saved plans that already exist, so a change that compiles can still break them.

- **Skills are saved in plans by their position in the enum.** Add a new one at the end of `Skill`, and never reorder or remove one. The same goes for any other enum whose encoding is derived with `codec`.
- **An item's ID never changes hands.** Plans refer to items by the IDs in the [game-data](https://github.com/leagueplans/game-data) repository, which are ours, not the game's. `AcceptedItems` keeps the next free ID, and a record of what became of items that have gone.
- **Renaming a field changes the JSON.** Most of the JSON formats are derived from the field names, so data files that are already written have to change too, such as those in `ui/src/main/web/data`.
- **The map's formats are published separately from the app.** `TileKey`, `TileIndex`, `Place`, and `GameMaps` describe files in the [map-tiles](https://github.com/leagueplans/map-tiles) repository. [`maprenderer`'s README](../maprenderer/README.md#what-it-writes) says how to change them safely.
- **A new league needs a field of its own in `LeagueTask`,** for its tier and area. `scraper` and `taskimporter` both name each league's field, so they need it too.

## Testing

From the repository's root, `sbt commonJVM/test` runs the tests on the JVM, and `sbt commonJS/test` runs the same ones as JavaScript.
