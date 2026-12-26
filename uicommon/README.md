# uicommon

What the app and the tools that run in a browser share: components such as buttons, dialogs, tooltips, and drop-downs, the theme, and Scala definitions for browser features and JavaScript libraries.

Nothing here knows about plans, players, items, or scrapes. That's what lets both `ui` and the tools build on it. Anything that does know about them belongs in `ui`, in the tool that needs it, or in `common`. A browser feature that only some browsers support belongs in the tool that uses it, so that the app can't come to rely on it.

## What goes where

In `src/main/scala/com/leagueplans/uicommon`:

- **`facades`** describes JavaScript to Scala, member for member, with no behaviour of its own. Some of its folders have a README that links to the definitions they were written from.
- **`wrappers`** puts a Scala interface over a façade, with types such as `Either` and `Future` in place of exceptions and promises.
- **`dom`** holds the components, which are built with [Laminar](https://laminar.dev).
- **`utils`** holds small additions to Laminar, Airstream, and the standard library.

`src/main/scala/com/raquo/airstream` holds a few event streams of our own. They're in [Airstream](https://github.com/raquo/Airstream)'s package because they need members that only its own package can see, so check them when Laminar is upgraded.

Stylesheets are in `src/main/web/styles`. `theme.css` holds the colours, fonts, and other variables that the rest are written with, and each project's `main.js` imports it.

## Before changing it

- **A change here affects `ui`, `taskimporter`, and `scrapereviewer`.** Compile all three with `sbt ui/compile taskimporter/compile scrapereviewer/compile`.
- **JavaScript libraries are declared in this folder's `package.json`,** not in the projects that use them. A façade describes one version of a library, so read the library's changes when upgrading it. The compiler can't tell when the two disagree.
- **An icon has to be added before it can be used.** The Font Awesome façades list only the icons in use, by name.
- **Components import their styles by paths such as `/styles/common/button.module.css`,** which each project's Vite configuration points here. A new folder directly under `styles` needs adding to `uicommonAliases` in [`vite.shared.js`](../vite.shared.js).

## Testing

From the repository's root, run `sbt uicommon/test`, after `npm install`. The tests run in Node, with no page, so try a component in the app to see that it works. There's nothing to run here on its own.
