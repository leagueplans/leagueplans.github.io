import { spawnSync } from "node:child_process";
import { join } from "node:path";
import { output, pullNumber, retry } from "./github.ts";

/** What's known of a preview once this has run. It's `unknown` until there's proof of anything else. */
export type State = "unknown" | "published" | "deleted";

export type Wrangler = (args: string[]) => { ok: boolean; stdout: string; stderr: string };
type Open = (url: string, options: { redirect: "manual" }) => Promise<Pick<Response, "status" | "headers">>;

export type Tools = {
  wrangler: Wrangler;
  open: Open;
  report: (values: { state: State; url?: string }) => void;
  /** Milliseconds before trying again, which grows with each try */
  wait: number;
};

const NOT_FOUND = "[code: 10025]";
const HOST = /^https:\/\/[a-z0-9-]+\.dev\.leagueplans\.com\/?$/;

const nameOf = (number: number) => `pr-${number}`;

/** Publishes a preview. If that fails, or any of its addresses isn't shown to ask visitors to sign in,
  * the preview is deleted, as publishing may have got part of the way. */
export async function publish(number: number, tools: Tools): Promise<void> {
  tools.report({ state: "unknown" });
  try {
    const { ok, stdout, stderr } = tools.wrangler(["preview", "--name", nameOf(number), "--json"]);
    if (!ok) throw new Error(`wrangler couldn't publish it:\n${stderr}\n${stdout}`);
    tools.report({ state: "published", url: await checkedAddress(stdout, tools) });
  } catch (error) {
    console.error(error);
    await remove(number, tools);
    throw new Error(`Deleted ${nameOf(number)}, as it couldn't be published and shown to be private`);
  }
}

async function checkedAddress(stdout: string, tools: Tools): Promise<string> {
  // Some versions of wrangler print their progress before the JSON
  const { preview, deployment } = JSON.parse(stdout.slice(stdout.search(/^\{/m)));
  const urls: string[] = [...(preview.urls ?? []), ...(deployment.urls ?? [])];
  const address = preview.urls?.[0];
  if (!address) throw new Error("It has no address");
  for (const url of urls) {
    if (!HOST.test(url)) throw new Error(`${url} isn't where previews belong`);
    if (!(await asksToSignIn(url, tools))) throw new Error(`${url} opens without signing in`);
  }
  return address;
}

/** Whether an address sends a visitor who isn't signed in to Cloudflare Access */
export function asksToSignIn(url: string, { open, wait }: Pick<Tools, "open" | "wait">): Promise<boolean> {
  // A new address can take a moment to work
  return retry(async () => {
    const response = await open(url, { redirect: "manual" });
    if (response.status >= 500 || response.status === 429) throw new Error(`${url} gave ${response.status}`);
    const to = response.headers.get("location");
    return response.status === 302 && to !== null && new URL(to, url).hostname.endsWith(".cloudflareaccess.com");
  }, 6, wait);
}

/** Deletes a preview, if there is one */
export async function remove(number: number, { wrangler, report, wait }: Omit<Tools, "open">): Promise<void> {
  report({ state: "unknown" });
  await retry(() => {
    const { ok, stdout, stderr } = wrangler(["preview", "delete", "--name", nameOf(number), "--skip-confirmation"]);
    if (!ok && !`${stdout}${stderr}`.includes(NOT_FOUND))
      throw new Error(`wrangler couldn't delete ${nameOf(number)}:\n${stderr}\n${stdout}`);
  }, 4, wait);
  report({ state: "deleted" });
}

const runWrangler: Wrangler = args => {
  const here = import.meta.dirname;
  const { status, error, stdout, stderr } = spawnSync(
    process.execPath,
    [join(here, "node_modules/wrangler/bin/wrangler.js"), ...args, "--config", join(here, "wrangler.json")],
    { cwd: here, encoding: "utf8", env: { ...process.env, WRANGLER_SEND_METRICS: "false", WRANGLER_HIDE_BANNER: "true" } }
  );
  if (error) throw error;
  return { ok: status === 0, stdout, stderr };
};

if (import.meta.main) {
  const tools: Tools = { wrangler: runWrangler, open: fetch, report: output, wait: 3000 };
  const number = pullNumber(process.env.NUMBER);
  await (process.env.ACTION === "delete" ? remove(number, tools) : publish(number, tools));
}
