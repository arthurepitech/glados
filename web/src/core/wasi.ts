/**
 * Runs glados.wasm, a WASI command compiled by GHC's wasm backend, with browser_wasi_shim: its
 * arguments, its standard input, files in a directory at "/", and its two outputs collected.
 * The page runs it in a worker; the tests run it in Node, the same way.
 */
import { ConsoleStdout, File, OpenFile, PreopenDirectory, WASI } from "@bjorn3/browser_wasi_shim";

export interface RunRequest {
  args: string[];
  stdin: string;
  /** Files of the directory "/", by name. */
  files: Record<string, string>;
}

export interface RunResult {
  stdout: string;
  stderr: string;
  /** The exit status, or null when the run was stopped (see `stopped`). */
  status: number | null;
  stopped: string | null;
  /** The files of "/" after the run, as bytes. */
  files: Record<string, Uint8Array>;
}

/** Beyond this much output a run is stopped: a program printing forever cannot fill memory. */
const OUTPUT_LIMIT = 1 << 20;

class OutputLimit extends Error {}

export async function runModule(module: WebAssembly.Module, request: RunRequest): Promise<RunResult> {
  const encoder = new TextEncoder();
  const stdout: Uint8Array[] = [];
  const stderr: Uint8Array[] = [];
  let written = 0;
  const collect = (into: Uint8Array[]) => (bytes: Uint8Array) => {
    written += bytes.length;
    into.push(bytes.slice());
    if (written > OUTPUT_LIMIT) throw new OutputLimit();
  };
  const directory = new PreopenDirectory("/", new Map(Object.entries(request.files).map(([name, text]) => [name, new File(encoder.encode(text))])));
  const wasi = new WASI(request.args, [], [new OpenFile(new File(encoder.encode(request.stdin))), new ConsoleStdout(collect(stdout)), new ConsoleStdout(collect(stderr)), directory], { debug: false });
  const instance = await WebAssembly.instantiate(module, { wasi_snapshot_preview1: wasi.wasiImport });
  let status: number | null = null;
  let stopped: string | null = null;
  try {
    status = wasi.start(instance as { exports: { memory: WebAssembly.Memory; _start: () => unknown } });
  } catch (error) {
    if (!(error instanceof OutputLimit)) throw error;
    stopped = `stopped after ${OUTPUT_LIMIT / 1024} KiB of output`;
  }
  const files: Record<string, Uint8Array> = {};
  for (const [name, entry] of directory.dir.contents) if (entry instanceof File) files[name] = entry.data;
  return { stdout: decode(stdout), stderr: decode(stderr), status, stopped, files };
}

function decode(chunks: Uint8Array[]): string {
  const total = new Uint8Array(chunks.reduce((size, chunk) => size + chunk.length, 0));
  let offset = 0;
  for (const chunk of chunks) {
    total.set(chunk, offset);
    offset += chunk.length;
  }
  return new TextDecoder().decode(total);
}
