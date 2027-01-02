import { readdirSync, readFileSync } from "fs";
import { resolve } from "path";

/** What the site's Scala libraries are licensed under.
  *
  * Their packages say which licence they use, but don't hold its text, or the copyright notice that
  * goes with it. So each project's are in a folder here, copied unchanged from its repository.
  * `licence` is what the packages say, to notice if a new version changes it.
  */
const scalaProjects = [
  { folder: "airstream", licence: "MIT", libraries: ["com.raquo:airstream"] },
  { folder: "cats", licence: "MIT", libraries: ["org.typelevel:cats-core", "org.typelevel:cats-kernel"] },
  {
    folder: "circe",
    licence: "Apache-2.0",
    libraries: ["io.circe:circe-core", "io.circe:circe-generic", "io.circe:circe-numbers", "io.circe:circe-parser", "io.circe:circe-scalajs"]
  },
  { folder: "ew", licence: "MIT", libraries: ["com.raquo:ew"] },
  { folder: "laminar", licence: "MIT", libraries: ["com.raquo:laminar"] },
  {
    folder: "scala",
    licence: "Apache-2.0",
    // The last is Scala's own library, compiled for Scala.js
    libraries: ["org.scala-lang:scala-library", "org.scala-lang:scala3-library", "org.scala-js:scalajs-scalalib"]
  },
  { folder: "scala-js", licence: "Apache-2.0", libraries: ["org.scala-js:scalajs-library", "org.scala-js:scalajs-javalib"] },
  { folder: "scala-js-dom", licence: "MIT", libraries: ["org.scala-js:scalajs-dom"] },
  { folder: "scala-js-java-securerandom", licence: "Apache-2.0", libraries: ["org.scala-js:scalajs-java-securerandom"] },
  { folder: "scala-js-macrotask-executor", licence: "Apache-2.0", libraries: ["org.scala-js:scala-js-macrotask-executor"] },
  { folder: "tuplez", licence: "MIT", libraries: ["app.tulz:tuplez-full-light"] }
];

/** Publishes the licences of the libraries that the site is built from, as most ask for. Fails the
  * build if it can't find one.
  *
  * @param fileName where to publish them, from the site's root
  * @param scalaLibraries the file that `sbt ui/scalaLibraries` lists the Scala libraries in
  * @returns a plugin for the page's bundle, and one for the workers', which are bundled separately,
  *          before the page's is finished
  */
export function licences(fileName, scalaLibraries) {
  const packages = new Set();

  /** Notes the npm packages that a bundle uses anything from, including styles and fonts */
  function findPackages(context, bundle) {
    // A font that a stylesheet names is only among the bundle's files
    const assets = Object.values(bundle).flatMap(file => file.originalFileNames ?? []);
    for (const id of [...context.getModuleIds(), ...assets]) {
      const path = resolve(context.environment.config.root, id.replace(/^\0/, ""));
      const directory = /^.*[\\/]node_modules[\\/](?:@[^\\/]+[\\/])?[^\\/]+(?=[\\/])/.exec(path)?.[0];
      if (directory) packages.add(directory);
    }
  }

  return {
    worker: {
      name: "find-worker-packages",
      generateBundle(_, bundle) {
        findPackages(this, bundle);
      }
    },
    page: {
      name: "licences",
      configureServer(server) {
        server.middlewares.use(`/${fileName}`, (_, res) => {
          res.statusCode = 404;
          res.end("Only a production build has the licences.");
        });
      },
      generateBundle(_, bundle) {
        findPackages(this, bundle);
        const libraries = [
          ...[...packages].map(readPackage),
          ...JSON.parse(readFileSync(scalaLibraries, "utf-8")).map(readScalaLibrary)
        ];
        const problems = libraries.flatMap(library => library.problem ?? []);
        if (problems.length > 0) this.error(`Can't publish the licences of the site's libraries:\n${problems.join("\n")}`);
        // The mark at the start tells browsers that it's UTF-8, as some servers don't, such as Vite's preview
        this.emitFile({ type: "asset", fileName, source: "\uFEFF" + format(libraries) });
      }
    }
  };
}

function readPackage(directory) {
  const { name, version, license } = JSON.parse(readFileSync(resolve(directory, "package.json"), "utf-8"));
  const text = readTexts(directory);
  return { name, version, licence: license, text, problem: text ? undefined : `- ${name} has no licence file in ${directory}` };
}

function readScalaLibrary({ name, version, licence }) {
  const project = scalaProjects.find(({ libraries }) => libraries.includes(name));
  const problem =
    !project ? `- ${name} isn't listed in ui/src/main/licences/licences.js (its package says "${licence}")` :
    project.licence !== licence ? `- ${name} ${version} is under "${licence}", but ui/src/main/licences/${project.folder} is for "${project.licence}"` :
    undefined;
  const text = project && readTexts(resolve(import.meta.dirname, project.folder));
  return { name, version, licence, text, problem: problem ?? (text ? undefined : `- ${name} has no licence file in ui/src/main/licences/${project.folder}`) };
}

/** A folder's licence, followed by the notice that some Apache-licensed projects want kept with it.
  * Undefined if there's no licence. */
function readTexts(directory) {
  const names = readdirSync(directory).sort();
  const licenceFiles = names.filter(name => /^(licen[sc]e|copying)/i.test(name));
  const noticeFiles = names.filter(name => /^notice/i.test(name));
  if (licenceFiles.length === 0) return undefined;
  return [...licenceFiles, ...noticeFiles]
    // Without the blank lines around it, but with the spaces that centre an Apache licence's title
    .map(name => readFileSync(resolve(directory, name), "utf-8").replace(/\r\n/g, "\n").replace(/^(\s*\n)+/, "").trimEnd())
    .join("\n\n");
}

/** Lists each text once, under every library that it's for */
function format(libraries) {
  const sections = Map.groupBy(libraries.toSorted((a, b) => a.name < b.name ? -1 : 1), library => library.text);
  return [
    "# Licences",
    "This site is built with the libraries below. Each licence is under the libraries that it's for.",
    ...[...sections].map(([text, [...users]]) =>
      `${users.map(({ name, version, licence }) => `## ${name} ${version}: ${licence}`).join("\n")}\n\n${text}`
    )
  ].join("\n\n") + "\n";
}
