/**
 * Reads rules.json, written by ci/check_rules.py, and decides what the page may claim. Only a
 * passing recording of the very commit the site is built from counts as verified: anything
 * else is said plainly, never shown as a success.
 */
import { isObject, isString } from "../core/json";

export interface Package {
  name: string;
  version: string;
  license: string;
  shipsWithGhc: boolean;
  parsing: boolean;
}

export interface Recording {
  commit: string;
  runner: string;
  image: string;
  compiler: string;
  snapshot: string;
  stack: string;
  packages: Package[];
  files: number;
  findings: { file: string; line: number; what: string }[];
  buildTools: string[];
  makefile: { rule: string; works: boolean }[];
  errors: { name: string; status: number; message: string; ok: boolean }[];
  passed: boolean;
}

export type RulesCheck = { state: "missing" } | { state: "verified" | "failed"; recording: Recording } | { state: "stale"; recording: Recording; build: string };


function all<T>(values: unknown, read: (v: unknown) => T | null): T[] | null {
  if (!Array.isArray(values)) return null;
  const read_ = values.map(read);
  return read_.every((v): v is T => v !== null) ? read_ : null;
}

/** Validates the JSON from CI. Anything malformed reads as no recording at all. */
export function parseRecording(raw: unknown): Recording | null {
  if (!isObject(raw) || !isString(raw.commit) || !isString(raw.runner) || !isString(raw.compiler) || typeof raw.passed !== "boolean") return null;
  const packages = all(raw.packages, (p) =>
    isObject(p) && isString(p.name) && isString(p.version) && isString(p.license) && typeof p.ships_with_ghc === "boolean" && typeof p.parsing === "boolean"
      ? { name: p.name, version: p.version, license: p.license, shipsWithGhc: p.ships_with_ghc, parsing: p.parsing }
      : null,
  );
  const sources = isObject(raw.sources) ? raw.sources : null;
  const findings = sources === null ? null : all(sources.findings, (f) => (isObject(f) && isString(f.file) && typeof f.line === "number" && isString(f.what) ? { file: f.file, line: f.line, what: f.what } : null));
  const buildTools = all(raw.build_tools, (t) => (isString(t) ? t : null));
  const errors = all(raw.errors, (e) => (isObject(e) && isString(e.case) && typeof e.status === "number" && isString(e.message) && typeof e.ok === "boolean" ? { name: e.case, status: e.status, message: e.message, ok: e.ok } : null));
  if (packages === null || packages.length === 0 || sources === null || typeof sources.files !== "number" || findings === null || buildTools === null || errors === null || !isObject(raw.makefile)) return null;
  return {
    commit: raw.commit,
    runner: raw.runner,
    image: isString(raw.image) ? raw.image : "",
    compiler: raw.compiler,
    snapshot: isString(raw.snapshot) ? raw.snapshot : "",
    stack: isString(raw.stack) ? raw.stack : "",
    packages: [...packages].sort((a, b) => a.name.localeCompare(b.name)),
    files: sources.files,
    findings,
    buildTools,
    makefile: Object.entries(raw.makefile).map(([rule, works]) => ({ rule, works: works === true })),
    errors,
    passed: raw.passed,
  };
}

/** Trusts neither the passed flag alone nor a recording of another commit. */
export function rulesCheck(raw: unknown, buildCommit: string | undefined): RulesCheck {
  const recording = parseRecording(raw);
  if (recording === null) return { state: "missing" };
  const clean =
    recording.passed &&
    recording.packages.every((p) => !p.parsing) &&
    recording.findings.length === 0 &&
    recording.buildTools.length === 0 &&
    recording.makefile.every((r) => r.works) &&
    recording.errors.every((e) => e.ok);
  if (!clean) return { state: "failed", recording };
  if (buildCommit === undefined || buildCommit === "" || buildCommit !== recording.commit) return { state: "stale", recording, build: buildCommit ?? "" };
  return { state: "verified", recording };
}

export function shortSha(commit: string): string {
  return commit.slice(0, 7);
}

/** "19 packages, none of them a parsing library", or how many are. */
export function summary(recording: Recording): string {
  const total = recording.packages.length;
  const parsing = recording.packages.filter((p) => p.parsing).length;
  const packages = `${total} package${total === 1 ? "" : "s"} in the build`;
  return parsing === 0 ? `${packages}, none of them a parsing library` : `${packages}, ${parsing} of them parsing libraries`;
}
