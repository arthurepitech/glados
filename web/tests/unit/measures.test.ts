import { describe, expect, it } from "vitest";
import { measuresOf } from "../../src/subject/measures";

const COMMIT = "0123456789abcdef0123456789abcdef01234567";

const recorded = {
  commit: COMMIT,
  suites: { unit: 166, integration: 156 },
  lines: { covered: 2787, total: 2987 },
  branches: { covered: 1959, total: 2220 },
  minimum: 80,
};

describe("the figures of the tests", () => {
  it("are shown for the commit the site is built from, the percents rounded down", () => {
    expect(measuresOf(recorded, COMMIT)).toEqual({ unit: 166, integration: 156, lines: 93, branches: 88 });
    expect(measuresOf({ ...recorded, lines: { covered: 1999, total: 2000 } }, COMMIT)?.lines).toBe(99);
  });

  it("are not shown for another commit, or for a build without one", () => {
    expect(measuresOf(recorded, "f".repeat(40))).toBeNull();
    expect(measuresOf(recorded, undefined)).toBeNull();
    expect(measuresOf(recorded, "")).toBeNull();
  });

  it("read anything malformed as nothing to show", () => {
    expect(measuresOf(undefined, COMMIT)).toBeNull();
    expect(measuresOf({ ...recorded, suites: { unit: 166 } }, COMMIT)).toBeNull();
    expect(measuresOf({ ...recorded, suites: { unit: -1, integration: 156 } }, COMMIT)).toBeNull();
    expect(measuresOf({ ...recorded, lines: { covered: 3000, total: 2987 } }, COMMIT)).toBeNull();
    expect(measuresOf({ ...recorded, branches: { covered: 0, total: 0 } }, COMMIT)).toBeNull();
    expect(measuresOf({ ...recorded, lines: { covered: 2787.5, total: 2987 } }, COMMIT)).toBeNull();
  });
});
