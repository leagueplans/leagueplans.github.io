import assert from "node:assert/strict";
import { test } from "node:test";
import { checkPrivate, publish, remove, type Tools } from "./publish.ts";

const page = "https://pr-5.dev.leagueplans.com";
const deployment = "https://1a2b3c4d.dev.leagueplans.com";
const answer = (status: number, location?: string) => async () => ({ status, headers: new Headers(location ? { location } : {}) });
const challenge = async () => ({ status: 403, headers: new Headers({ "cf-mitigated": "challenge" }) });
const signIn = answer(302, "https://team.cloudflareaccess.com/cdn-cgi/access/login/x");
const published = (urls = [page]) => JSON.stringify({ preview: { urls }, deployment: { urls: [deployment] } });

/** Stands in for wrangler, Cloudflare, and the workflow, noting what's asked for and reported */
function fakeTools({ publishes = {}, deletes = [{}], open = signIn }: { publishes?: object; deletes?: object[]; open?: Tools["open"] } = {}) {
  const calls: string[] = [];
  const states: string[] = [];
  const tools: Tools = {
    wrangler: args => {
      calls.push(args.join(" "));
      const result = args[1] === "delete" ? (deletes.length > 1 ? deletes.shift() : deletes[0]) : publishes;
      return { ok: true, stdout: published(), stderr: "", ...result };
    },
    open, wait: 0, report: ({ state, url }) => states.push(url ? `${state} ${url}` : state)
  };
  return { calls, states, tools };
}
const failure = { ok: false, stderr: "Authentication error [code: 10000]" };

test("publishes a preview, and reports its address", async () => {
  const { calls, states, tools } = fakeTools();
  await publish(5, tools);
  assert.deepEqual(calls, ["preview --name pr-5 --json"]);
  assert.deepEqual(states, ["unknown", `published ${page}`]);
});

test("finds the address after wrangler's progress", async () => {
  const { states, tools } = fakeTools({ publishes: { stdout: `Building {list}...\nUploaded 3 files\n${published()}` } });
  await publish(5, tools);
  assert.equal(states.at(-1), `published ${page}`);
});

test("publishes a preview if Cloudflare challenges the check", async () => {
  const { states, tools } = fakeTools({ open: challenge });
  await publish(5, tools);
  assert.equal(states.at(-1), `published ${page}`);
});

test("deletes a preview that opens without signing in, or that wasn't published properly", async () => {
  const opens = (exposed: string): Tools["open"] => url => (url === exposed ? answer(200)() : signIn());
  const down: Tools["open"] = async () => { throw new Error("down"); };
  for (const options of [
    { open: opens(page) }, { open: opens(deployment) }, { open: down }, { publishes: { stdout: "Published!" } },
    { publishes: { stdout: published([]) } }, { publishes: { stdout: published(["https://pr-5.example.workers.dev"]) } },
    { publishes: failure }
  ]) {
    const { calls, states, tools } = fakeTools(options);
    await assert.rejects(publish(5, tools), /Deleted pr-5/);
    assert.equal(calls.at(-1), "preview delete --name pr-5 --skip-confirmation");
    assert.equal(states.at(-1), "deleted");
  }
});

test("never claims that a preview is gone if it couldn't be deleted", async () => {
  const { calls, states, tools } = fakeTools({ open: answer(200), deletes: [failure] });
  await assert.rejects(publish(5, tools), /couldn't delete pr-5/);
  assert.equal(calls.length, 5);
  assert.equal(states.at(-1), "unknown");
});

test("tries again to delete, and doesn't mind if there's nothing there", async () => {
  for (const deletes of [[failure, {}], [{ ok: false, stderr: "Preview not found. [code: 10025]" }]]) {
    const { states, tools } = fakeTools({ deletes });
    await remove(5, tools);
    assert.equal(states.at(-1), "deleted");
  }
});

test("only accepts Cloudflare's sign-in page, or its challenge", async () => {
  for (const open of [signIn, challenge]) await checkPrivate(page, { open, wait: 0 });
  for (const open of [answer(200), answer(403), answer(404), answer(302, "/elsewhere"), answer(302, "https://cloudflareaccess.com.example.com/")])
    await assert.rejects(checkPrivate(page, { open, wait: 0 }), /instead of asking to sign in/);
});

test("tries an address again after a passing fault", async () => {
  const answers = [async () => { throw new Error("not yet"); }, answer(503), answer(429), signIn];
  await checkPrivate(page, { open: () => answers.shift()!(), wait: 0 });
  assert.equal(answers.length, 0);
});
