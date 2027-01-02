# scraper

Reads game data from the [Old School RuneScape Wiki](https://oldschool.runescape.wiki), and some of each item's from the game itself, and writes it as files for the app or for the tools that maintain the app's data. It never changes the app's data itself.

## Running it

From the repository's root:

```bash
sbt "scraper/run scraper=league-tasks league=6 target-directory=tmp"
```

Each argument is a `key=value` pair. If a value has a space in it, quote the pair inside the command, as in `sbt 'scraper/run scraper=items "pages=Abyssal whip|Coins" …'`.

| Argument | Used by | Meaning |
|---|---|---|
| `scraper` | Every scrape | What to scrape: `items`, `league-tasks`, `shops`, or `skill-icons` |
| `target-directory` | Every scrape | Where to write. It's created if it doesn't exist. Git ignores `tmp` |
| `league` | `league-tasks` | The league's number, from `1` for Twisted to `6` for Demonic Pacts |
| `original-items` | `items`, `shops` | The accepted items to compare with, such as `../game-data/items/items.json` in a checkout of [game-data](https://github.com/leagueplans/game-data). If there's no such file, every item counts as new |
| `shop-overrides` | `shops` | The corrections to make to what the wiki says, such as `../game-data/shops/overrides.json` in the same checkout. It has to exist |
| `pages` | `items`, optional | Scrapes only these wiki pages, separated by <code>&#124;</code>. It's for trying a change to the scraper: every accepted item on another page is then reported as removed, so don't apply the result |

The [Scrape](../.github/workflows/scrape.yml) workflow can run the `skill-icons` scrape on GitHub, and opens a pull request with the result.

**Don't run a full `items` scrape to try a change.** It makes thousands of requests to the wiki, so use `pages` for that. The other two scrapes make a few dozen at most. The scraper sends about ten requests a second, and gives its name and this repository's address with each one.

## What it writes

Everything goes under the target directory:

| Scrape | File | What happens to it next |
|---|---|---|
| Every scrape | `scrape-report.md` | Read it: see below |
| `items` | `dump/data/changeset.json`: the items added, removed, and changed since the accepted ones | [`scrapeapplier`](../scrapeapplier) applies it as far as that can go without a person, and the rest is reviewed with [`scrapereviewer`](../scrapereviewer) |
| `items` | `dump/dynamic/assets/images/items/`: the icons that are new or look different | The same tools copy them in with the items |
| `league-tasks` | `dump/data/tasks.json`: every task in the league | `taskimporter` merges it into the app's tasks |
| `skill-icons` | `dump/dynamic/assets/images/skill-icons/` | They're copied into `ui/src/main/web/dynamic` |

Logs go to `logs/run.log` in the folder that sbt runs in, and each run replaces the last one's.

## The report

**Read `scrape-report.md` after every scrape,** rather than relying on sbt to say that it worked. It says whether the scrape finished, and lists every request that failed and every page that couldn't be read.

- **A page that can't be read doesn't stop a scrape.** Whatever couldn't be read is left out of the files. For league tasks that can be a single task, reported under the page that holds the whole league's.
- **An item on a page that couldn't be read isn't reported as removed.** The changeset lists it as withheld instead.
- **An `items` scrape also says which of the game's caches it used,** and lists the items whose game IDs differ in it: see below.
- **If a request failed, treat the changeset's removals with suspicion.** The scraper can't tell which pages the request would have returned.

A scrape stops at once if the target directory already has a `scrape-report.md`, so that two scrapes' files don't mix. Clear the directory first.

## What comes from the game

The wiki decides which items there are, and gives their names, their icons, and whether they can be banked or equipped. The rest comes from the game's own data, its cache, which [`gamecache`](../gamecache) reads. Editors make mistakes and leave fields blank, and the game doesn't.

| Field | From the game | If the game can't say |
|---|---|---|
| Stacking in the inventory | Yes for a `stackable` of 1, and no for 0 | A `stackable` of 2 leaves it to the wiki |
| Stacking in the bank | Yes for a `stackable` of 0 or 1, and no for 2 | |
| Whether it can be noted | Yes if it has a noted form | |
| Examine text | The game's text | The wiki's, if the game's has no letters in it |
| Equipment slot | Its position when worn, if the wiki says that it can be equipped | The wiki's |

- **An item that the game's data doesn't have takes every field from the wiki.** That includes items with no game ID, and those that the game names "Null", as it has removed them.
- **A page can give one item several game IDs.** If they differ on a field, the wiki's value is used, and the report lists the item.
- **If the game's data can't be read, the scrape stops before it asks the wiki for anything.** Going on would put the wiki's mistakes back.

## Changing it

- **Pages are read as templates, not HTML.** The scraper asks the wiki's API for each page's source, and parses the templates and links in it. An editor can change a template at any time, so a scrape that worked last month can fail today.
- **A new league needs a scraper of its own,** as each league's page is laid out differently, and a field of its own in `LeagueTask`, in `common`.
- **An icon is downloaded only if the wiki's copy has changed** since the accepted one, going by the digest the wiki gives for each file. It's written out only if the picture itself looks different, as the wiki sometimes stores the same picture again.
