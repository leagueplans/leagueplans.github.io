import type { Source } from "./decide.ts";
import { github, listAll, pullNumber, type GitHub } from "./github.ts";
import type { State } from "./publish.ts";

/** github-actions[bot], which this workflow's token comments as */
const BOT = 41898282;
const MARKER = /^<!-- pr-preview (\{.*\}) -->/;

export type Published = { url: string } & Source;

/** How a preview now stands. A problem leaves the last preview as it was, unless `now` says otherwise. */
export type Outcome =
  | { kind: "ready"; published: Published }
  | { kind: "problem"; problem: string; now?: "deleted" | "unknown" }
  | { kind: "deleted" };

/** What a comment records for the next run to read. `mayBeUp` lasts until a preview is known to have been
  * published or deleted. */
export type Record = { kind: Outcome["kind"]; published?: Published; mayBeUp?: true };

/** How a preview stands, from what was asked for and what's known to have happened */
export function outcomeOf(
  { action, state, url, problem, run, source }:
    { action: string; state: State | ""; url: string; problem: string; run: string; source: Source }
): Outcome {
  if (action === "explain") return { kind: "problem", problem };
  if (action === "delete")
    return state === "deleted" ? { kind: "deleted" } : { kind: "problem", problem: `[Deleting it](${run}) failed.`, now: "unknown" };
  if (state === "published") return { kind: "ready", published: { url, ...source } };
  const failed = `[Publishing it](${run}) failed.`;
  return state === "" ? { kind: "problem", problem: failed } : { kind: "problem", problem: failed, now: state };
}

function recordOf(outcome: Outcome, previous?: Record): Record {
  const { kind } = outcome;
  if (kind === "ready") return { kind, published: outcome.published };
  if (kind === "deleted" || outcome.now === "deleted") return { kind };
  if (outcome.now === "unknown" || previous?.mayBeUp) return { kind, mayBeUp: true };
  return { kind, ...(previous?.published && { published: previous.published }) };
}

export function compose(number: number, outcome: Outcome, previous?: Record): string {
  const record = recordOf(outcome, previous);
  // A branch's name could otherwise end the HTML comment early
  const state = JSON.stringify(record).replaceAll(">", "\\u003e");
  return `<!-- pr-preview ${state} -->\n${describe(number, outcome, record)}`;
}

function describe(number: number, outcome: Outcome, { published, mayBeUp }: Record): string {
  switch (outcome.kind) {
    case "ready":
      return `**[Open the preview](${outcome.published.url})**\n\nIt shows ${contents(outcome.published)}. Each push to this pull request updates it.`;
    case "deleted":
      return "The preview has been deleted.";
    case "problem":
      if (mayBeUp)
        return `**A preview may still be up**\n\n${outcome.problem}\n\nLook for \`pr-${number}\` in Cloudflare. Removing the label, or closing the pull request, tries again to delete it.`;
      return published
        ? `**The preview is out of date**\n\n${outcome.problem}\n\n[The last preview](${published.url}) is still up, showing ${contents(published)}.`
        : `**There's no preview**\n\n${outcome.problem}`;
  }
}

const contents = ({ commit, base, baseCommit }: Source) =>
  `${short(commit)} merged into \`${base.replaceAll("`", "")}\` at ${short(baseCommit)}`;
const short = (commit: string) => commit.slice(0, 9);

function recordIn(comment: any, number: number): Record | undefined {
  const state = comment.user?.id === BOT ? MARKER.exec(comment.body)?.[1] : undefined;
  if (state === undefined) return undefined;
  try {
    const { published, ...record }: Record = JSON.parse(state);
    return { ...record, ...(published && isPlausible(published, number) && { published }) };
  } catch {
    // Someone has damaged it. It still has to be found, to be replaced.
    return { kind: "problem" };
  }
}

/** Anyone who can write to the repository can edit the bot's comments, so this keeps the workflow from
  * repeating a link that isn't to this pull request's preview */
const isPlausible = ({ url, commit, base, baseCommit }: Published, number: number) =>
  url.replace(/\/$/, "") === `https://pr-${number}.dev.leagueplans.com`
  && [commit, baseCommit].every(name => /^[0-9a-f]{40,64}$/.test(name))
  && /^\S+$/.test(base);

const recordsOf = async (number: number, call: GitHub) =>
  (await listAll(call, `issues/${number}/comments`)).flatMap(comment => {
    const record = recordIn(comment, number);
    return record ? [{ id: comment.id as number, record }] : [];
  });

/** What the last comment about a pull request's preview recorded, if there is one */
export const lastRecord = async (number: number, call: GitHub): Promise<Record | undefined> =>
  (await recordsOf(number, call)).at(-1)?.record;

/** Says how a preview now stands, leaving only one comment about it.
  *
  * An edit notifies nobody. So a new comment replaces the last one when a preview becomes available,
  * stops being up to date, is lost, or may be up when it shouldn't be. Otherwise the last one is edited.
  */
export async function comment(number: number, outcome: Outcome, call: GitHub): Promise<void> {
  const existing = await recordsOf(number, call);
  const last = existing.at(-1);
  if (outcome.kind === "deleted" && !last) return;

  const body = compose(number, outcome, last?.record);
  const record = recordOf(outcome, last?.record);
  const isNews = record.kind !== last?.record.kind
    || (record.mayBeUp && !last.record.mayBeUp)
    || (last.record.published && !record.published);
  const edited = !isNews || record.kind === "deleted" ? last : undefined;
  if (edited) await call(`issues/comments/${edited.id}`, { method: "PATCH", body: { body } });
  else await call(`issues/${number}/comments`, { method: "POST", body: { body } });
  for (const old of existing)
    if (old !== edited) await call(`issues/comments/${old.id}`, { method: "DELETE" });
}

if (import.meta.main) {
  const { NUMBER, ACTION = "", STATE = "", URL: url = "", PROBLEM = "", RUN = "", COMMIT = "", BASE = "", BASE_COMMIT = "" } = process.env;
  const source = { commit: COMMIT, base: BASE, baseCommit: BASE_COMMIT };
  const outcome = outcomeOf({ action: ACTION, state: STATE as State | "", url, problem: PROBLEM, run: RUN, source });
  await comment(pullNumber(NUMBER), outcome, github);
}
