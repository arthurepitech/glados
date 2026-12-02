import { describe, expect, it } from "vitest";
import { parseRecording, rulesCheck, summary } from "../../src/subject/recording";

const COMMIT = "0123456789abcdef0123456789abcdef01234567";

const recording = {
  commit: COMMIT,
  runner: "Linux x86_64",
  image: "haskell:9.10.3-slim-bookworm@sha256:abc",
  compiler: "The Glorious Glasgow Haskell Compilation System, version 9.10.3",
  snapshot: "lts-24.69",
  stack: "3.3.1",
  packages: [
    { name: "base", version: "4.20.2.0", license: "BSD-3", ships_with_ghc: true, parsing: false },
    { name: "containers", version: "0.7", license: "BSD-3", ships_with_ghc: true, parsing: false },
  ],
  sources: { files: 31, findings: [] },
  build_tools: [],
  makefile: { all: true, re: true, clean: true, fclean: true },
  errors: [{ case: "part 1: an unbound variable", status: 84, message: "*** ERROR : variable foo is not bound.", ok: true }],
  passed: true,
};

describe("the recording of the rules check", () => {
  it("is verified only for the commit the site is built from", () => {
    expect(rulesCheck(recording, COMMIT).state).toBe("verified");
    expect(rulesCheck(recording, "f".repeat(40)).state).toBe("stale");
    expect(rulesCheck(recording, undefined).state).toBe("stale");
    expect(rulesCheck(undefined, COMMIT).state).toBe("missing");
  });

  it("fails on a parsing library, a finding, a rule or a status, whatever the passed flag says", () => {
    expect(rulesCheck({ ...recording, packages: [{ ...recording.packages[0], name: "parsec", parsing: true }] }, COMMIT).state).toBe("failed");
    expect(rulesCheck({ ...recording, sources: { files: 31, findings: [{ file: "src/A.hs", line: 3, what: "imports Text.Read" }] } }, COMMIT).state).toBe("failed");
    expect(rulesCheck({ ...recording, makefile: { ...recording.makefile, re: false } }, COMMIT).state).toBe("failed");
    expect(rulesCheck({ ...recording, errors: [{ ...recording.errors[0], status: 1, ok: false }] }, COMMIT).state).toBe("failed");
    expect(rulesCheck({ ...recording, build_tools: ["happy:happy"] }, COMMIT).state).toBe("failed");
  });

  it("reads anything malformed as no recording", () => {
    expect(parseRecording({ ...recording, packages: [] })).toBeNull();
    expect(parseRecording({ ...recording, packages: [{ name: "base" }] })).toBeNull();
    expect(parseRecording("nothing")).toBeNull();
  });

  it("sums up the packages", () => {
    const parsed = parseRecording(recording);
    expect(parsed === null ? "" : summary(parsed)).toBe("2 packages in the build, none of them a parsing library");
  });
});
