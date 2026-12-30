import assert from "node:assert/strict";
import { test } from "node:test";
import { fakeGitHub, pull } from "./fakes.ts";
import { settle, type Decided } from "./settle.ts";

const settleFor = (decided: Partial<Decided> = {}, changes: object = {}, labeller = "owner") =>
  settle(
    { number: 5, action: "build", commit: "head1", base: "main", problem: "", build: "success", run: "https://run", ...decided },
    "owner",
    fakeGitHub({
      "pulls/5": pull(changes),
      "issues/5/events": [{ event: "labeled", label: { name: "preview" }, actor: { login: labeller } }]
    }).call
  );

test("publishes a successful build", async () => assert.deepEqual(await settleFor(), { action: "publish" }));

test("says when a build failed", async () =>
  assert.deepEqual(await settleFor({ build: "failure" }), { action: "explain", problem: "The [build](https://run) failed." }));

test("passes a problem on", async () =>
  assert.deepEqual(await settleFor({ action: "explain", problem: "A conflict.", build: "skipped" }), { action: "explain", problem: "A conflict." }));

test("deletes the preview if it's no longer wanted, whatever was decided", async () => {
  for (const changes of [{ state: "closed" }, { labels: [] }])
    for (const action of ["build", "explain", "delete", ""])
      assert.deepEqual(await settleFor({ action }, changes), { action: "delete" });
});

test("leaves a pull request that has changed to its next run", async () => {
  for (const action of ["build", "explain"]) {
    assert.equal((await settleFor({ action }, { head: { sha: "head2" } })).action, "none");
    assert.equal((await settleFor({ action }, { base: { ref: "another" } })).action, "none");
  }
  assert.equal((await settleFor({ action: "delete" })).action, "none");
});

test("says so if the first job failed", async () => {
  const settled = await settleFor({ action: "", commit: "", base: "", build: "skipped" });
  assert.ok(settled.action === "explain" && settled.problem.includes("https://run"));
});

test("doesn't publish if someone else has added the label since", async () =>
  assert.equal((await settleFor({}, {}, "bot")).action, "none"));
