import { describe, expect, it } from "vitest";
import { parseExplanation } from "../../src/core/explain";
import { formatSize } from "../../src/core/format";
import { goldenCases, outcomeOf, parseDifferences, recordedBy, sameOutcome, type GoldenCase } from "../../src/core/golden";
import { examples } from "../../src/core/examples";
import { verdictOf } from "../../src/ui/lisp-view";

describe("the comparison suite", () => {
  const cases = goldenCases();

  it("has every program with Chez's recording, the subject's examples first", () => {
    expect(cases.length).toBeGreaterThan(80);
    expect(cases[0]?.name.startsWith("subject-")).toBe(true);
    expect(cases.at(-1)?.name.startsWith("difference-")).toBe(true);
    expect(recordedBy()).toMatch(/^Chez Scheme 10\.\d+\.\d+, debian:trixie-slim@sha256:[0-9a-f]{64}, Debian archive snapshot \d{8}T\d{6}Z$/);
  });

  it("gives each difference on purpose its reason and GLaDOS's own output", () => {
    const differing = cases.filter((c) => c.difference !== null);
    expect(differing.map((c) => c.name)).toEqual(cases.filter((c) => c.name.startsWith("difference-")).map((c) => c.name));
    for (const c of differing) expect(c.difference?.reason.length).toBeGreaterThan(20);
  });

  it("reads outcome files and the list of differences", () => {
    expect(outcomeOf({ "x/a.out": "1\n", "x/a.code": "0\n" }, "a")).toEqual({ stdout: "1\n", stderr: "", status: 0 });
    expect(outcomeOf({ "x/a.out": "1\n" }, "a")).toBeNull();
    expect(parseDifferences("# comment\nname\twhy it differs\n\nbad line\n")).toEqual(new Map([["name", "why it differs"]]));
  });
});

describe("the verdict of part 1", () => {
  const chez = { stdout: "42\n", stderr: "", status: 0 };
  const plain: GoldenCase = { name: "x", source: "(* 21 2)", chez, difference: null };
  const differing: GoldenCase = { name: "d", source: "1.5", chez, difference: { reason: "integers only", glados: { stdout: "", stderr: "*** ERROR\n", status: 84 } } };

  it("says identical only when the three parts are", () => {
    expect(verdictOf(plain, false, chez).kind).toBe("same");
    expect(verdictOf(plain, false, { ...chez, status: 84 }).kind).toBe("diff");
    expect(sameOutcome(chez, { ...chez, stderr: "x" })).toBe(false);
  });

  it("explains a difference on purpose, and refuses to compare an edited program", () => {
    expect(verdictOf(differing, false, { stdout: "", stderr: "*** ERROR\n", status: 84 })).toEqual({ kind: "purpose", text: "Different on purpose: integers only" });
    expect(verdictOf(differing, false, chez).kind).toBe("diff");
    expect(verdictOf(plain, true, chez).kind).toBe("edited");
    expect(verdictOf(plain, false, null).kind).toBe("diff");
  });
});

describe("the examples of part 2", () => {
  it("come in the order of the page, the input of input.gld with them", () => {
    const all = examples();
    expect(all[0]?.name).toBe("hello");
    expect(all.find((e) => e.name === "input")?.input).toBe("Chell\n29\n");
  });
});

describe("the explanation of a program", () => {
  const step = { calls: [{ function: "<main>", index: 0, ip: 0 }], stack: ["1"], locals: [["x", null]], instruction: "PUSH_CONST 0", line: 1, column: 5, globals: [["x", "1"]], printed: "", error: null };
  const document = {
    tokens: [{ line: 1, column: 1, kind: "name", text: "x" }],
    tree: { label: "program", line: 1, column: 1, children: [{ label: "assign x", line: 1, column: 1, children: [] }] },
    bytecode: { constants: 1, names: ["x"], functions: [{ index: 0, name: "<main>", params: 0, locals: [], captures: [], code: [{ op: "PUSH_CONST 0", note: "1", line: 1, column: 5 }] }] },
    trace: { steps: [step], complete: true },
    error: null,
  };

  it("reads what glados --explain writes", () => {
    const parsed = parseExplanation(JSON.stringify(document));
    expect(parsed?.tokens).toHaveLength(1);
    expect(parsed?.functions?.[0]?.code[0]?.note).toBe("1");
    expect(parsed?.steps?.[0]?.locals).toEqual([["x", null]]);
    expect(parsed?.complete).toBe(true);
  });

  it("refuses what is not such a document", () => {
    expect(parseExplanation("not json")).toBeNull();
    expect(parseExplanation(JSON.stringify({ tokens: [{ line: "1" }] }))).toBeNull();
    expect(parseExplanation(JSON.stringify({ ...document, trace: { steps: [{ ...step, stack: [1] }], complete: true } }))).toBeNull();
  });

  it("keeps an error and the stages before it", () => {
    const parsed = parseExplanation(JSON.stringify({ tokens: [], tree: null, bytecode: null, trace: null, error: { stage: "syntax", line: 1, column: 5, message: "m", text: "p.gld:1:5: syntax error: m" } }));
    expect(parsed?.error).toEqual({ stage: "syntax", line: 1, column: 5, text: "p.gld:1:5: syntax error: m" });
    expect(parsed?.tree).toBeNull();
  });
});

describe("sizes", () => {
  it("writes kilobytes and megabytes", () => {
    expect(formatSize(512 * 1024)).toBe("512 KB");
    expect(formatSize(2.25 * 1024 * 1024)).toBe("2.3 MB");
  });
});
