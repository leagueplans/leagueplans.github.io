import assert from "node:assert/strict";
import { test } from "node:test";
import { comment, compose, outcomeOf, type Outcome, type Record } from "./comment.ts";
import { fakeGitHub } from "./fakes.ts";

const source = { commit: "0123456789".repeat(4), base: "main", baseCommit: "fedcba9876".repeat(4) };
const published = { url: "https://pr-5.dev.leagueplans.com", ...source };
const ready: Outcome = { kind: "ready", published };
const problem: Outcome = { kind: "problem", problem: "It broke." };
const user = { id: 41898282 };

const old = (id: number, outcome: Outcome, previous?: Record) => ({ id, user, body: compose(5, outcome, previous) });

/** What's done to a pull request with these comments, and what the comment then says */
async function after(outcome: Outcome, ...comments: object[]) {
  const { call, changes, bodies } = fakeGitHub({ "issues/5/comments": comments });
  await comment(5, outcome, call);
  return { changes, body: bodies.at(-1) ?? "" };
}
const post = "POST issues/5/comments";

test("posts the first comment, saying what the preview was made from", async () => {
  const { changes, body } = await after(ready);
  assert.deepEqual(changes, [post]);
  assert.match(body, /\[Open the preview\]\(https:\/\/pr-5\.dev\.leagueplans\.com\)/);
  assert.match(body, /shows 012345678 merged into `main` at fedcba987/);
});

test("edits the comment if nothing has changed but the commits", async () =>
  assert.deepEqual((await after(ready, old(7, ready))).changes, ["PATCH issues/comments/7"]));

test("replaces the comment when a preview goes out of date, still linking to it", async () => {
  const { changes, body } = await after(problem, old(7, ready));
  assert.deepEqual(changes, [post, "DELETE issues/comments/7"]);
  assert.match(body, /out of date/);
  assert.match(body, /\(https:\/\/pr-5\.dev\.leagueplans\.com\) is still up, showing 012345678/);
});

test("remembers what's published through several problems", async () => {
  const { changes, body } = await after(problem, old(8, problem, { kind: "ready", published }));
  assert.deepEqual(changes, ["PATCH issues/comments/8"]);
  assert.match(body, /is still up/);
});

test("replaces the comment when a preview is available again", async () =>
  assert.deepEqual((await after(ready, old(7, problem))).changes, [post, "DELETE issues/comments/7"]));

test("doesn't link to a preview that's gone, or that may be open to anyone", async () => {
  const gone = await after({ ...problem, now: "deleted" }, old(7, ready));
  assert.match(gone.body, /There's no preview/);
  const unsure = await after({ ...problem, now: "unknown" }, old(7, ready));
  assert.match(unsure.body, /A preview may still be up/);
  for (const { body } of [gone, unsure]) assert.doesNotMatch(body, /https:/);
});

test("keeps saying that a preview may be up until that's settled, and notifies once", async () => {
  const unsure = old(8, { ...problem, now: "unknown" });
  const first = await after({ ...problem, now: "unknown" }, old(7, problem));
  assert.deepEqual(first.changes, [post, "DELETE issues/comments/7"]);

  const later = await after({ kind: "problem", problem: "A conflict." }, unsure);
  assert.deepEqual(later.changes, ["PATCH issues/comments/8"]);
  assert.match(later.body, /A preview may still be up/);
  const evenLater = await after(problem, { ...unsure, body: later.body });
  assert.match(evenLater.body, /A preview may still be up/);

  assert.match((await after({ ...problem, now: "deleted" }, unsure)).body, /There's no preview/);
  assert.match((await after(ready, unsure)).body, /Open the preview/);
});

test("says that a preview is deleted without notifying, and only if there was a comment", async () => {
  const { changes, body } = await after({ kind: "deleted" }, old(6, problem), old(7, ready));
  assert.deepEqual(changes, ["PATCH issues/comments/7", "DELETE issues/comments/6"]);
  assert.doesNotMatch(body, /https:/);
  assert.deepEqual((await after({ kind: "deleted" })).changes, []);
});

test("leaves everyone else's comments alone", async () => {
  const copied = { ...old(6, ready), user: { id: 1 } };
  const quoted = { id: 7, user, body: `See ${compose(5, ready)}` };
  assert.deepEqual((await after(ready, copied, quoted)).changes, [post]);
});

test("doesn't repeat a link that someone has put in the bot's comment", async () => {
  for (const change of [
    { url: "https://example.com" }, { url: "https://pr-6.dev.leagueplans.com" },
    { commit: "[x](https://example.com)" }, { base: "main [x](https://example.com)" }
  ]) {
    const edited = old(7, { kind: "ready", published: { ...published, ...change } });
    const { body } = await after(problem, edited);
    assert.match(body, /There's no preview/);
    assert.doesNotMatch(body, /https:/);
  }
});

test("replaces a comment that someone has damaged", async () => {
  for (const state of ["{not JSON}", '{"kind":"ready","published":{}}']) {
    const damaged = { id: 7, user, body: `<!-- pr-preview ${state} -->` };
    assert.deepEqual((await after(ready, damaged)).changes, [post, "DELETE issues/comments/7"]);
    assert.deepEqual((await after({ kind: "deleted" }, damaged)).changes, ["PATCH issues/comments/7"]);
  }
});

test("notifies when the last preview is lost, even after another problem", async () => {
  const outOfDate = old(8, problem, { kind: "ready", published });
  const { changes, body } = await after({ ...problem, now: "deleted" }, outOfDate);
  assert.deepEqual(changes, [post, "DELETE issues/comments/8"]);
  assert.match(body, /There's no preview/);
});

test("keeps a branch's name from breaking the comment", async () => {
  const odd: Outcome = { kind: "ready", published: { ...published, base: "a-->`b" } };
  const [marker = ""] = compose(5, odd).split("\n");
  assert.equal(marker.indexOf("-->"), marker.length - 3);
  assert.deepEqual((await after(odd, old(7, odd))).changes, ["PATCH issues/comments/7"]);
});

test("only says what's known to have happened", () => {
  const given = { url: published.url, problem: "A conflict.", run: "https://run", source };
  const outcome = (action: string, state: "" | "unknown" | "published" | "deleted") => {
    const result = outcomeOf({ action, state, ...given });
    return result.kind === "problem" ? `problem, ${result.now ?? "as it was"}` : result.kind;
  };
  assert.deepEqual(outcomeOf({ action: "publish", state: "published", ...given }), ready);
  assert.equal(outcome("publish", ""), "problem, as it was");
  assert.equal(outcome("publish", "deleted"), "problem, deleted");
  assert.equal(outcome("publish", "unknown"), "problem, unknown");
  assert.equal(outcome("delete", "deleted"), "deleted");
  assert.equal(outcome("delete", ""), "problem, unknown");
  assert.equal(outcome("delete", "unknown"), "problem, unknown");
  assert.equal(outcome("explain", ""), "problem, as it was");
});
