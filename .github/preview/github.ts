import { appendFileSync } from "node:fs";

export type Request = { method?: "GET" | "POST" | "PATCH" | "DELETE"; body?: unknown };

/** Calls GitHub's API for this repository, giving undefined for anything that isn't there */
export type GitHub = (path: string, request?: Request) => Promise<any>;

export const sleep = (ms: number): Promise<void> => new Promise(resolve => setTimeout(resolve, ms));

/** Tries again after a failure, waiting longer each time, and gives up with the last one */
export async function retry<T>(attempt: () => T | Promise<T>, tries = 4, wait = 2000): Promise<T> {
  for (let tried = 1; ; tried++) {
    try {
      return await attempt();
    } catch (error) {
      if (tried >= tries) throw error;
      await sleep(wait * tried);
    }
  }
}

export const github: GitHub = async (path, { method = "GET", body } = {}) => {
  const response = await retry(async () => {
    const response = await fetch(`https://api.github.com/repos/${process.env.GITHUB_REPOSITORY}/${path}`, {
      method,
      headers: {
        accept: "application/vnd.github+json",
        authorization: `Bearer ${process.env.GH_TOKEN}`,
        "x-github-api-version": "2022-11-28"
      },
      ...(body !== undefined && { body: JSON.stringify(body) })
    });
    if (response.status >= 500) throw new Error(`${method} ${path} failed: ${response.status}`);
    return response;
  });
  if (response.status === 404) return undefined;
  if (!response.ok) throw new Error(`${method} ${path} failed: ${response.status} ${await response.text()}`);
  return response.status === 204 ? undefined : response.json();
};

/** Every item of a list that GitHub gives in pages */
export async function listAll(call: GitHub, path: string): Promise<any[]> {
  const items = [];
  for (let page = 1; ; page++) {
    const next: any[] = (await call(`${path}?per_page=100&page=${page}`)) ?? [];
    items.push(...next);
    if (next.length < 100) return items;
  }
}

/** Passes values on to the workflow's later steps. None may span lines, as each could then set others. */
export function output(values: Record<string, string | number>): void {
  for (const [name, value] of Object.entries(values)) {
    if (/[\r\n]/.test(String(value))) throw new Error(`${name} spans more than one line`);
    appendFileSync(process.env.GITHUB_OUTPUT!, `${name}=${value}\n`);
  }
}

/** The number in a pull request's address, from the workflow's environment */
export function pullNumber(text: string | undefined): number {
  if (!/^[1-9]\d{0,8}$/.test(text ?? "")) throw new Error(`${text} isn't a pull request's number`);
  return Number(text);
}
