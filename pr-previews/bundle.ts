import { cpSync, lstatSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import { join } from "node:path";

/** The site has about 120 files and is 11 MB, without the items' icons */
const siteLimits = { files: 2000, bytes: 100 * 1024 * 1024 };

/** The items' icons come from the live site. There are over 17,000, and Cloudflare allows 20,000 files. */
const redirects = "/assets/images/items/* https://www.leagueplans.com/assets/images/items/:splat 302\n";

const headers = "/*\n  X-Robots-Tag: noindex\n";

/** Fails unless the directory holds a site of a reasonable size, made only of ordinary files.
  *
  * The build ran the pull request's code, so what it made can't be trusted. A link could otherwise
  * publish a file from the machine that this runs on.
  */
export function check(directory: string, limits = siteLimits): void {
  let files = 0;
  let bytes = 0;
  const visit = (path: string) => {
    for (const name of readdirSync(path)) {
      const child = join(path, name);
      const stats = lstatSync(child);
      if (stats.isDirectory()) visit(child);
      else if (!stats.isFile()) throw new Error(`${child} isn't an ordinary file`);
      else {
        files++;
        bytes += stats.size;
      }
      if (files > limits.files || bytes > limits.bytes) throw new Error("The bundle is too large to be the site");
    }
  };
  visit(directory);
  if (!lstatSync(join(directory, "index.html"), { throwIfNoEntry: false })?.isFile())
    throw new Error("The bundle has no index.html");
}

/** Copies a bundle that passes the check, with settings of our own in place of any it came with, and
  * the plans to try it with */
export function prepare(from: string, to: string, plans: string, about: object): void {
  check(from);
  rmSync(to, { recursive: true, force: true });
  cpSync(from, to, { recursive: true });
  const write = (name: string, content: string) => {
    rmSync(join(to, name), { recursive: true, force: true });
    writeFileSync(join(to, name), content);
  };
  write("_redirects", redirects);
  write("_headers", headers);
  write(".assetsignore", "");
  // For the site's footer to offer
  rmSync(join(to, "test-plans"), { recursive: true, force: true });
  cpSync(plans, join(to, "test-plans"), { recursive: true });
  write("test-plans/index.json", JSON.stringify(readdirSync(plans).sort()));
  // For the site to say which pull request it is
  write("preview.json", JSON.stringify(about));
}

if (import.meta.main) {
  const { BUNDLE, NUMBER, COMMIT, BASE, BASE_COMMIT } = process.env;
  const about = { number: Number(NUMBER), commit: COMMIT, base: BASE, baseCommit: BASE_COMMIT };
  prepare(BUNDLE!, join(import.meta.dirname, "bundle"), join(import.meta.dirname, "plans"), about);
}
