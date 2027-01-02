# scrapereviewer

A page for settling what an item scrape found but nothing could decide by itself, such as what became of an item that's left the wiki. It shows each change next to the accepted item, and applies your answers to a checkout of [game-data](https://github.com/leagueplans/game-data), where the accepted items are.

It's a tool for whoever maintains the app's data, and is never deployed. The rules for what an answer does to the items are in [`scrapeapplier`](../scrapeapplier), whose README also says how a scrape gets from the wiki to the app. `items` is the only kind of data reviewed so far; another would get a package of its own beside it.

## Running it

You need Chrome or Edge, as other browsers can't let a page open a folder.

From the repository's root, after `npm install`, in two terminals:

```bash
sbt "~scrapereviewer/fastLinkJS"
```

```bash
npm run scrapereviewer
```

Then open `http://localhost:5174`.

## Reviewing a scrape

1. Get the changes to review into `tmp/dump`, in your checkout of `game-data`. Either unzip `items-to-review` there, from a run of `game-data`'s "Update the game data" workflow, or [run the scraper](../scraper) with the checkout's `tmp` as its target directory. In both cases, pull the checkout first.
2. Press **Pick game-data checkout**, and choose the checkout's folder.
3. On the **Removed** tab, answer every item: these are accepted items that the scrape didn't find.
4. Look through the other tabs. New items, changed details, and new icons are accepted unless you say otherwise, and only changed details can be rejected.
5. Press **Preview changes**, read what will be written, then press **Apply these changes**.
6. Commit the changes to `items`, and open a pull request in `game-data`.

Each answer for a removed item does something different to its ID, which saved plans refer to it by:

| Answer | When it's right | What happens |
|---|---|---|
| **Keep the item as it is** | The page is still on the wiki, and the scrape misread it | Nothing. The next scrape reports it again |
| **This is the same item** | The wiki moved it to another page, which is among the new items | It keeps its ID, with the new page's details |
| **Merged into this** | The game replaced it with an item that already exists | Its ID is retired, and plans show the other item instead |
| **Gone for good** | It's left the game, and nothing took its place | Its ID is retired, and plans still show the item as it was |

**If the page says that some requests failed, consider scraping again.** Items can then look removed when their pages were never fetched.

## Good to know

- **Your answers are saved as you give them,** in `tmp/review-progress.json`, so you can close the page and carry on later. Nothing in `items` changes until you apply.
- **A preview that finds a problem can't be applied.** It checks that no ID would come to mean another item, and that no icon is missing.
- **If applying fails partway, apply again.** The accepted items are written after the icons, so nothing is lost.
- **A changeset can be applied only once.** It's then renamed to `changeset.applied.json`.

## Changing it

- **Decide what an answer does in `scrapeapplier`,** not here, so that it's covered by the checks there. This project shows the changes, and reads and writes the files.
- **`DirectoryPicker` belongs here rather than in [`uicommon`](../uicommon),** as the app mustn't use something that only some browsers have.
- **A review can have thousands of changes,** after a long gap or a change to the scraper. Lists are shown a page at a time, and files are written one after another.
