import { spawnSync } from "node:child_process";
import { readFileSync } from "node:fs";
import { lastRecord } from "./comment.ts";
import { github, listAll, output, type GitHub } from "./github.ts";

export const LABEL = "preview";

/** The commits that a preview is made from */
export type Source = { commit: string; base: string; baseCommit: string };

export type Decision =
  | { action: "none"; why: string }
  | { action: "delete"; number: number }
  | ({ action: "explain"; number: number; problem: string } & Source)
  | ({ action: "build"; number: number } & Source);

export type Event = {
  repository: { id: number };
  pull_request: { number: number };
  label?: { name: string };
};

export type Git = {
  /** The latest commit of one of this repository's branches */
  tip: (branch: string) => string;
  conflict: (baseCommit: string, commit: string) => boolean;
};

/** Problems that stop a pull request having an up-to-date preview, as its comment puts them */
export const problems = {
  conflict: (base: string) =>
    `This pull request conflicts with ${code(base)}. A push that fixes the conflict updates the preview. If the conflict goes away because ${code(base)} changed, remove the label and add it again.`,
  labelledBy: (login: string | undefined) =>
    `Only a preview label added by the maintainer counts, and this one was added by ${code(login ?? "someone else")}. Remove the label and add it again.`
};

const code = (name: string) => `\`${name.replaceAll("`", "")}\``;

/** What to do about a pull request's preview.
  *
  * This goes by how the pull request is now, as the event that started the workflow may be out of date.
  */
export async function decide(event: Event, maintainer: string, call: GitHub, git: Git): Promise<Decision> {
  const { number } = event.pull_request;
  const pull = await call(`pulls/${number}`);
  if (pull?.head.repo?.id !== event.repository.id)
    return { action: "none", why: "The pull request isn't from this repository" };

  if (!isWanted(pull)) {
    // Every pull request that closes gets here, and most never had a preview
    const mayExist = hasLabel(pull) || event.label?.name === LABEL || ((await lastRecord(number, call))?.kind ?? "deleted") !== "deleted";
    return mayExist ? { action: "delete", number } : { action: "none", why: "It has no preview, and wants none" };
  }

  const base: string = pull.base.ref;
  const source = { commit: pull.head.sha as string, base, baseCommit: git.tip(base) };
  const labeller = await lastLabeller(number, call);
  if (labeller !== maintainer)
    return { action: "explain", number, problem: problems.labelledBy(labeller), ...source };
  if (git.conflict(source.baseCommit, source.commit))
    return { action: "explain", number, problem: problems.conflict(base), ...source };
  return { action: "build", number, ...source };
}

export const isWanted = (pull: any): boolean => pull.state === "open" && hasLabel(pull);

const hasLabel = (pull: any): boolean => pull.labels.some((label: any) => label.name === LABEL);

/** Who last added the preview label, unless it's been removed since. A pull request can have the label
  * without either event, as renaming another label to `preview` records nothing. */
export async function lastLabeller(number: number, call: GitHub): Promise<string | undefined> {
  const events = await listAll(call, `issues/${number}/events`);
  const last = events.filter(({ event, label }) => ["labeled", "unlabeled"].includes(event) && label.name === LABEL).at(-1);
  return last?.event === "labeled" ? last.actor?.login : undefined;
}

/** Reads commits from the checkout that this runs in, without running anything in them */
export function gitIn(directory: string): Git {
  const run = (...args: string[]) => {
    const { status, error, stdout, stderr } = spawnSync("git", args, { cwd: directory, encoding: "utf8" });
    if (error) throw error;
    return { status, stdout: stdout.trim(), stderr };
  };
  const succeed = (...args: string[]) => {
    const { status, stdout, stderr } = run(...args);
    if (status !== 0) throw new Error(`git ${args.join(" ")} failed:\n${stderr}`);
    return stdout;
  };
  return {
    tip: branch => {
      succeed("fetch", "--quiet", "origin", `refs/heads/${branch}`);
      return succeed("rev-parse", "FETCH_HEAD");
    },
    conflict: (baseCommit, commit) => {
      succeed("fetch", "--quiet", "origin", commit);
      const { status, stderr } = run("merge-tree", "--write-tree", baseCommit, commit);
      if (status !== 0 && status !== 1) throw new Error(`git merge-tree failed:\n${stderr}`);
      return status === 1;
    }
  };
}

if (import.meta.main) {
  const event = JSON.parse(readFileSync(process.env.GITHUB_EVENT_PATH!, "utf8"));
  const decision = await decide(event, process.env.MAINTAINER!, github, gitIn(process.cwd()));
  console.log(decision);
  output(decision);
}
