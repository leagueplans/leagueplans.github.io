import { isWanted, lastLabeller } from "./decide.ts";
import { github, output, pullNumber, type GitHub } from "./github.ts";

export type Settled =
  | { action: "none"; why: string }
  | { action: "publish" | "delete" }
  | { action: "explain"; problem: string };

/** What the decide job passed on, and how the build went. If that job failed, there's no action. */
export type Decided = {
  number: number; action: string; commit: string; base: string; problem: string; build: string; run: string;
};

/** What to do now that it's this run's turn. The pull request may have changed since the first
  * decision. A change that isn't dealt with here has a run of its own on the way. */
export async function settle(decided: Decided, maintainer: string, call: GitHub): Promise<Settled> {
  const pull = await call(`pulls/${decided.number}`);
  if (!isWanted(pull)) return { action: "delete" };
  if (!decided.action) return { action: "explain", problem: `[Looking at the pull request](${decided.run}) failed. Remove the label and add it again.` };
  if (decided.action === "delete") return { action: "none", why: "The label is back" };
  if (pull.head.sha !== decided.commit || pull.base.ref !== decided.base)
    return { action: "none", why: "The pull request has changed since" };
  if (decided.action === "explain") return { action: "explain", problem: decided.problem };
  if ((await lastLabeller(decided.number, call)) !== maintainer)
    return { action: "none", why: "Someone else has added the label since" };
  switch (decided.build) {
    case "success": return { action: "publish" };
    case "failure": return { action: "explain", problem: `The [build](${decided.run}) failed.` };
    default: return { action: "none", why: `The build was ${decided.build}` };
  }
}

if (import.meta.main) {
  const { NUMBER, ACTION = "", COMMIT = "", BASE = "", PROBLEM = "", BUILD = "", RUN = "", MAINTAINER = "" } = process.env;
  const settled = await settle(
    { number: pullNumber(NUMBER), action: ACTION, commit: COMMIT, base: BASE, problem: PROBLEM, build: BUILD, run: RUN },
    MAINTAINER,
    github
  );
  console.log(settled);
  output(settled);
}
