import type { GitHub } from "./github.ts";

/** Stands in for GitHub, giving each path's answer without its query, and noting what's changed */
export function fakeGitHub(answers: { [path: string]: unknown }) {
  const changes: string[] = [];
  const bodies: string[] = [];
  const call: GitHub = async (path, { method = "GET", body } = {}) => {
    if (method === "GET") return answers[path.split("?")[0]!];
    changes.push(`${method} ${path}`);
    if (body) bodies.push((body as { body: string }).body);
  };
  return { call, changes, bodies };
}

/** A pull request that's ready to preview, other than what's given */
export const pull = (changes: object = {}) => ({
  state: "open", labels: [{ name: "bug" }, { name: "preview" }], base: { ref: "main" },
  head: { sha: "head1", repo: { id: 1 } }, ...changes
});
