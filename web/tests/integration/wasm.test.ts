/**
 * The WebAssembly build against the native one: glados.wasm, run in Node through the page's
 * WASI runner, must print what the native binary prints for every program of part 1's
 * comparison suite and every example of part 2 (the expected outputs the native tests check).
 */
import { readFileSync, readdirSync } from "node:fs";
import { beforeAll, describe, expect, it } from "vitest";
import { runModule, type RunResult } from "../../src/core/wasi";

const repository = (path: string) => new URL(`../../../${path}`, import.meta.url);
const read = (path: string) => readFileSync(repository(path), "utf8");
const readIfThere = (path: string) => {
  try {
    return read(path);
  } catch {
    return "";
  }
};

let module: WebAssembly.Module;

beforeAll(async () => {
  module = await WebAssembly.compile(readFileSync(new URL("../../src/wasm/glados.wasm", import.meta.url)));
});

const outcome = (result: RunResult) => ({ stdout: result.stdout, stderr: result.stderr, status: result.status });
const expected = (base: string) => ({ stdout: readIfThere(`${base}.out`), stderr: readIfThere(`${base}.err`), status: Number.parseInt(read(`${base}.code`).trim(), 10) });

const differences = new Set(
  read("tests/golden/differences.txt")
    .split("\n")
    .filter((line) => line !== "" && !line.startsWith("#"))
    .map((line) => line.split("\t")[0]),
);

// A million tail calls take seconds in WebAssembly under Node: every test gets a minute.
describe("part 1 in WebAssembly", { timeout: 60_000 }, () => {
  const names = readdirSync(repository("tests/golden/lisp")).map((file) => file.replace(/\.scm$/, ""));
  it.each(names)("%s prints what the native binary prints", async (name) => {
    const result = await runModule(module, { args: ["glados", "--lisp"], stdin: read(`tests/golden/lisp/${name}.scm`), files: {} });
    expect(outcome(result)).toEqual(expected(differences.has(name) ? `tests/golden/glados/${name}` : `tests/golden/chez/${name}`));
  });
});

describe("part 2 in WebAssembly", { timeout: 60_000 }, () => {
  const names = readdirSync(repository("examples/glados"))
    .filter((file) => file.endsWith(".gld"))
    .map((file) => file.replace(/\.gld$/, ""));
  it.each(names)("%s runs from a file as natively", async (name) => {
    const path = `examples/glados/${name}.gld`;
    const result = await runModule(module, { args: ["glados", `${name}.gld`], stdin: readIfThere(`examples/glados/${name}.in`), files: { [`${name}.gld`]: read(path) } });
    const want = expected(`tests/integration/expected/glados/${name}`);
    expect(outcome(result)).toEqual({ ...want, stderr: want.stderr.replaceAll(path, `${name}.gld`) });
  });

  it("writes a bytecode file that starts with GLADOS and the format version", async () => {
    const result = await runModule(module, { args: ["glados", "--compile", "out.gbc", "p.gld"], stdin: "", files: { "p.gld": "print(1)\n" } });
    expect(result.status).toBe(0);
    expect(Array.from(result.files["out.gbc"]?.subarray(0, 7) ?? [])).toEqual([71, 76, 65, 68, 79, 83, 1]);
  });

  it("explains a program as JSON", async () => {
    const result = await runModule(module, { args: ["glados", "--explain", "p.gld"], stdin: "", files: { "p.gld": "x = 1 + 2\nprint(x)\n" } });
    expect(result.status).toBe(0);
    expect(JSON.parse(result.stdout)).toMatchObject({ error: null, trace: { complete: true } });
  });

  it("stops a program that prints without end", async () => {
    const result = await runModule(module, { args: ["glados", "p.gld"], stdin: "", files: { "p.gld": "while True:\n    print('cake')\n" } });
    expect(result.status).toBeNull();
    expect(result.stopped).toBe("stopped after 1024 KiB of output");
  });
});
