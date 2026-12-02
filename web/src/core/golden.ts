/**
 * Part 1's comparison suite, read from the repository at build time: each program of
 * tests/golden/lisp, what Chez Scheme printed for it in CI (tests/golden/chez), and for the
 * programs where GLaDOS differs on purpose, why and what GLaDOS prints (tests/golden/glados).
 */

export interface Outcome {
  stdout: string;
  stderr: string;
  status: number;
}

export interface GoldenCase {
  name: string;
  source: string;
  chez: Outcome;
  /** When GLaDOS differs from Chez on purpose: why, and its own expected outcome. */
  difference: { reason: string; glados: Outcome } | null;
}

type Files = Record<string, string>;

const programs: Files = import.meta.glob("../../../tests/golden/lisp/*.scm", { query: "?raw", import: "default", eager: true });
const chez: Files = import.meta.glob("../../../tests/golden/chez/*", { query: "?raw", import: "default", eager: true });
const glados: Files = import.meta.glob("../../../tests/golden/glados/*", { query: "?raw", import: "default", eager: true });
const differences: Files = import.meta.glob("../../../tests/golden/differences.txt", { query: "?raw", import: "default", eager: true });

const baseName = (path: string): string => path.slice(path.lastIndexOf("/") + 1);

/** The outcome of NAME in a directory of NAME.out, NAME.err and NAME.code files. */
export function outcomeOf(files: Files, name: string): Outcome | null {
  const find = (extension: string) => Object.entries(files).find(([path]) => baseName(path) === `${name}.${extension}`)?.[1];
  const code = find("code");
  if (code === undefined) return null;
  return { stdout: find("out") ?? "", stderr: find("err") ?? "", status: Number.parseInt(code.trim(), 10) };
}

/** differences.txt: a name, a tab, the reason; # starts a comment. */
export function parseDifferences(text: string): Map<string, string> {
  const reasons = new Map<string, string>();
  for (const line of text.split("\n")) {
    if (line.trim() === "" || line.startsWith("#")) continue;
    const tab = line.indexOf("\t");
    if (tab > 0) reasons.set(line.slice(0, tab), line.slice(tab + 1).trim());
  }
  return reasons;
}

/** Chez's recording: the version and the image it ran in. */
export function recordedBy(): string {
  return (Object.entries(chez).find(([path]) => baseName(path) === "RECORDED")?.[1] ?? "").trim();
}

export function goldenCases(): GoldenCase[] {
  const reasons = parseDifferences(Object.values(differences)[0] ?? "");
  return Object.entries(programs)
    .map(([path, source]) => {
      const name = baseName(path).replace(/\.scm$/, "");
      const recorded = outcomeOf(chez, name);
      if (recorded === null) throw new Error(`golden: no recording of Chez for ${name}`);
      const reason = reasons.get(name);
      const own = outcomeOf(glados, name);
      return { name, source, chez: recorded, difference: reason !== undefined && own !== null ? { reason, glados: own } : null };
    })
    .sort((a, b) => order(a.name) - order(b.name) || a.name.localeCompare(b.name));
}

/** The examples of the subject, in its order. */
const SUBJECT = ["foo", "error", "call", "lambda1", "lambda2", "lambda3", "function1", "if1", "if2", "if3", "builtins1", "builtins2", "builtins3", "superior", "factorial", "sexpressions"];

/** The subject's examples first, in the subject's order, then the rest, the differences last. */
function order(name: string): number {
  if (name.startsWith("subject-")) {
    const index = SUBJECT.indexOf(name.slice("subject-".length));
    return index < 0 ? SUBJECT.length : index;
  }
  return name.startsWith("difference-") ? 200 : 100;
}

export function sameOutcome(a: Outcome, b: Outcome): boolean {
  return a.stdout === b.stdout && a.stderr === b.stderr && a.status === b.status;
}
