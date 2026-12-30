import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { compose } from "./comment.ts";
import { decide, gitIn, problems } from "./decide.ts";
import { fakeGitHub, pull } from "./fakes.ts";

const labelled = (login: string, name = "preview") => ({ event: "labeled", label: { name }, actor: { login } });
const source = { commit: "head1", base: "main", baseCommit: "tip-of-main" };

function decideFor(
  { changes = {}, label, events = [labelled("owner")], comments = [], conflict = false }:
    { changes?: object; label?: string; events?: object[]; comments?: object[]; conflict?: boolean } = {}
) {
  const { call } = fakeGitHub({ "pulls/5": pull(changes), "issues/5/events": events, "issues/5/comments": comments });
  const event = { repository: { id: 1 }, pull_request: { number: 5 }, ...(label && { label: { name: label } }) };
  return decide(event, "owner", call, { tip: branch => `tip-of-${branch}`, conflict: () => conflict });
}

test("builds the latest commits of the pull request and its base", async () => {
  assert.deepEqual(await decideFor(), { action: "build", number: 5, ...source });
  assert.deepEqual(await decideFor({ changes: { base: { ref: "below" } } }),
    { action: "build", number: 5, commit: "head1", base: "below", baseCommit: "tip-of-below" });
});

test("says when there's a conflict", async () =>
  assert.deepEqual(await decideFor({ conflict: true }), { action: "explain", number: 5, problem: problems.conflict("main"), ...source }));

test("ignores forks, whatever their state", async () => {
  for (const repo of [{ id: 2 }, null])
    for (const state of ["open", "closed"])
      assert.equal((await decideFor({ changes: { state, head: { sha: "head1", repo } }, label: "preview" })).action, "none");
});

test("only counts a label that the maintainer was the last to add", async () => {
  const refused = await decideFor({ events: [labelled("owner"), labelled("bot")] });
  assert.deepEqual(refused, { action: "explain", number: 5, problem: problems.labelledBy("bot"), ...source });
  assert.equal((await decideFor({ events: [labelled("bot"), labelled("owner"), labelled("bot", "bug")] })).action, "build");
});

test("doesn't count a label that the maintainer has removed since", async () => {
  const removed = { ...labelled("owner"), event: "unlabeled" };
  assert.equal((await decideFor({ events: [labelled("owner"), removed] })).action, "explain");
  assert.equal((await decideFor({ events: [labelled("owner"), removed, labelled("owner")] })).action, "build");
});

test("deletes the preview of a pull request that's closed, or has just lost its label", async () => {
  assert.deepEqual(await decideFor({ changes: { state: "closed" } }), { action: "delete", number: 5 });
  assert.deepEqual(await decideFor({ changes: { labels: [] }, label: "preview" }), { action: "delete", number: 5 });
});

test("tries again to delete a preview when the pull request closes, if its comment says it may be up", async () => {
  const user = { id: 41898282 };
  const closed = { state: "closed", labels: [] };
  const failed = { id: 7, user, body: compose(5, { kind: "problem", problem: "", now: "unknown" }) };
  const deleted = { id: 7, user, body: compose(5, { kind: "deleted" }) };
  assert.equal((await decideFor({ changes: closed, comments: [failed] })).action, "delete");
  assert.equal((await decideFor({ changes: closed, comments: [deleted] })).action, "none");
  assert.equal((await decideFor({ changes: closed })).action, "none");
});

test("finds a branch's latest commit, and conflicts with it, without changing the checkout", () => {
  const root = mkdtempSync(join(tmpdir(), "preview-"));
  try {
    const origin = join(root, "origin");
    const clone = join(root, "clone");
    mkdirSync(origin);
    const git = (...args: string[]) =>
      execFileSync("git", ["-c", "user.name=t", "-c", "user.email=t@localhost", ...args], { cwd: origin, encoding: "utf8", stdio: "pipe" }).trim();
    const commit = (file: string, text: string) => {
      writeFileSync(join(origin, file), text);
      git("add", ".");
      git("commit", "--quiet", "-m", text);
      return git("rev-parse", "HEAD");
    };
    git("init", "--quiet", "-b", "main");
    git("config", "uploadpack.allowAnySHA1InWant", "true");
    commit("a", "first");
    execFileSync("git", ["clone", "--quiet", origin, clone], { stdio: "pipe" });
    git("switch", "--quiet", "-c", "same-file");
    const sameFile = commit("a", "theirs");
    git("switch", "--quiet", "-c", "other-file", "main");
    const otherFile = commit("b", "theirs");
    git("switch", "--quiet", "main");
    const latest = commit("a", "ours");

    const { tip, conflict } = gitIn(clone);
    assert.equal(tip("main"), latest);
    assert.equal(conflict(latest, sameFile), true);
    assert.equal(conflict(latest, otherFile), false);
    assert.throws(() => tip("missing"), /failed/);
    assert.throws(() => conflict(latest, "0".repeat(40)), /failed/);
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
});
