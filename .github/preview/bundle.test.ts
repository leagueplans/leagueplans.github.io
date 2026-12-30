import assert from "node:assert/strict";
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, symlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { afterEach, beforeEach, test } from "node:test";
import { check, prepare } from "./bundle.ts";

let root: string;
let bundle: string;
beforeEach(() => {
  root = mkdtempSync(join(tmpdir(), "preview-"));
  bundle = join(root, "bundle");
  mkdirSync(join(bundle, "assets"), { recursive: true });
  writeFileSync(join(bundle, "index.html"), "<p>");
  writeFileSync(join(bundle, "assets/a.js"), "12345");
});
afterEach(() => rmSync(root, { recursive: true, force: true }));

test("accepts a site", () => check(bundle));

test("refuses links", () => {
  mkdirSync(join(root, "outside"));
  // A junction, which Windows allows without special rights, and is an ordinary link elsewhere
  symlinkSync(join(root, "outside"), join(bundle, "assets/link"), "junction");
  assert.throws(() => check(bundle), /isn't an ordinary file/);
});

test("refuses too many files, or too much in them", () => {
  assert.throws(() => check(bundle, { files: 1, bytes: 100 }), /too large/);
  assert.throws(() => check(bundle, { files: 10, bytes: 7 }), /too large/);
});

test("refuses a bundle with no page", () => {
  rmSync(join(bundle, "index.html"));
  assert.throws(() => check(bundle), /no index.html/);
});

test("replaces settings in the bundle, and what was there before, and adds the plans", () => {
  writeFileSync(join(bundle, "_redirects"), "/ https://example.com");
  mkdirSync(join(bundle, "_headers"));
  const to = join(root, "to");
  mkdirSync(to);
  writeFileSync(join(to, "old.js"), "");
  mkdirSync(join(bundle, "test-plans"));
  writeFileSync(join(bundle, "test-plans/Theirs.plan.gz"), "");
  const plans = join(root, "plans");
  mkdirSync(plans);
  for (const name of ["Large", "Every effect"]) writeFileSync(join(plans, `${name}.plan.gz`), name);
  prepare(bundle, to, plans, { number: 5 });
  const read = (name: string) => readFileSync(join(to, name), "utf8");
  assert.match(read("_redirects"), /^\/assets\/images\/items\/\* https:\/\/www\.leagueplans\.com\//);
  assert.match(read("_headers"), /noindex/);
  assert.deepEqual(JSON.parse(read("preview.json")), { number: 5 });
  assert.deepEqual(JSON.parse(read("test-plans/index.json")), ["Every effect.plan.gz", "Large.plan.gz"]);
  assert.equal(read("test-plans/Large.plan.gz"), "Large");
  assert.equal(existsSync(join(to, "test-plans/Theirs.plan.gz")), false);
  assert.equal(read("assets/a.js"), "12345");
  assert.equal(existsSync(join(to, "old.js")), false);
});
