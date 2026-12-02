import type { RunResult } from "../core/wasi";
import { h } from "./dom";

/** A run as a terminal would show it: the standard output, the error output, the status. */
export function renderOutcome(label: string, result: { stdout: string; stderr: string; status: number | null; stopped?: string | null }): HTMLElement {
  const status = result.status === null ? (result.stopped ?? "stopped") : `exit status ${result.status}`;
  return h(
    "div",
    { class: "outcome", "data-status": result.status === null ? "stopped" : String(result.status) },
    h("p", { class: "outcome__label" }, h("span", {}, label), h("span", { class: `outcome__status ${result.status === 0 ? "outcome__status--ok" : "outcome__status--error"}` }, status)),
    h("pre", { class: "outcome__stdout", "aria-label": `${label}: standard output` }, result.stdout === "" ? "" : result.stdout),
    result.stderr === "" ? null : h("pre", { class: "outcome__stderr", "aria-label": `${label}: error output` }, result.stderr),
  );
}

/** The box of a run that has not finished yet. */
export function renderPending(label: string): HTMLElement {
  return h("div", { class: "outcome outcome--pending" }, h("p", { class: "outcome__label" }, h("span", {}, label), h("span", { class: "outcome__status" }, "running…")));
}

export function runFailed(error: unknown): RunResult {
  return { stdout: "", stderr: `The page could not run glados: ${error instanceof Error ? error.message : String(error)}`, status: null, stopped: "not run", files: {} };
}
