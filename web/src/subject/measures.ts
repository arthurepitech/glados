/**
 * Reads tests.json, written by ci/coverage.py in the CI run that builds the site: how many
 * examples each suite ran and how much of the code they covered. Figures of another commit,
 * or a malformed record, are not shown: the page keeps its placeholders.
 */
import { isNumber, isObject } from "../core/json";

interface Measures {
  unit: number;
  integration: number;
  /** Whole percents, rounded down, so that the page never claims more than was measured. */
  lines: number;
  branches: number;
}

const isCount = (v: unknown): v is number => isNumber(v) && Number.isInteger(v) && v >= 0;

function percent(raw: unknown): number | null {
  if (!isObject(raw) || !isCount(raw.covered) || !isCount(raw.total) || raw.total === 0 || raw.covered > raw.total) return null;
  return Math.floor((100 * raw.covered) / raw.total);
}

export function measuresOf(raw: unknown, buildCommit: string | undefined): Measures | null {
  if (!isObject(raw) || typeof raw.commit !== "string" || buildCommit === undefined || buildCommit === "" || raw.commit !== buildCommit) return null;
  const suites = isObject(raw.suites) ? raw.suites : null;
  const lines = percent(raw.lines);
  const branches = percent(raw.branches);
  if (suites === null || !isCount(suites.unit) || !isCount(suites.integration) || lines === null || branches === null) return null;
  return { unit: suites.unit, integration: suites.integration, lines, branches };
}
