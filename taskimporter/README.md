# taskimporter

A page for merging a new league's tasks into the ones the app already has. Many tasks come back from one league to the next, often reworded. The app keeps one list for all leagues, in which a returning task has one entry and one ID, and someone has to say which tasks are the same.

It's a tool for whoever maintains the app's data. It's never deployed, and changes no files itself: you load two, and download the result.

## Running it

From the repository's root, after `npm install`, in two terminals:

```bash
sbt "~taskimporter/fastLinkJS"
```

```bash
npm run taskimporter
```

Then open `http://localhost:5175`.

## Merging a league

1. Scrape the league's tasks with [`scraper`](../scraper), which writes them to `dump/data/tasks.json` in the folder you name.
2. In the page, load `ui/src/main/web/data/leagueTasks.json` under **Existing tasks**, and the scraped file under **Tasks to merge in**. Tasks with exactly the same name and description are merged straight away.
3. For each task left, find its match in the lists, which search the existing tasks by name and by description. Select it, and choose whether to keep the existing wording or take the new. If there's no match, press **New task**.
4. Press **Download updated tasks**, and replace `leagueTasks.json` with the file.

**To stop partway, download both files.** Next time, load the updated tasks as the existing ones, and the remaining tasks as the ones to merge in. Nothing is saved in the page, so reloading it loses every decision since the last download. A decision can't be undone either.

## Good to know

- **An ID must keep meaning the same task.** Saved plans record completed tasks by ID. Merging keeps the existing task's ID, whichever wording you choose, and a new task gets the next number after the highest. Merging into the wrong task would change what existing plans say was completed.
- **A file that can't be read is reported only in the browser's console.**
- **A new league needs code first.** Each league has a field of its own in `LeagueTask`, in `common`, which `TaskMerger` copies across by name. Leave a league out of `TaskMerger`, and its details are lost from every merged task.
