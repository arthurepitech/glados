/**
 * The page's access to glados.wasm: compiled once, each run in a fresh worker, stopped when it
 * runs longer than the time limit (a program that loops forever is ended, not the page).
 */
import type { RunRequest, RunResult } from "./wasi";
import wasmUrl from "../wasm/glados.wasm?url";

// A million calls take a few seconds in WebAssembly on a phone; a program still running after
// this is taken for one that never ends.
const TIME_LIMIT_MS = 20_000;

export interface Runtime {
  /** Bytes of WebAssembly downloaded, and how long it took to have the module ready. */
  size: number;
  readyMs: number;
  run(request: RunRequest): Promise<RunResult>;
}

export async function loadRuntime(): Promise<Runtime> {
  const started = performance.now();
  const response = await fetch(wasmUrl);
  if (!response.ok) throw new Error(`glados.wasm could not be downloaded (HTTP ${response.status})`);
  const bytes = await response.arrayBuffer();
  const module = await WebAssembly.compile(bytes);
  return {
    size: bytes.byteLength,
    readyMs: performance.now() - started,
    run: (request) => runInWorker(module, request),
  };
}

function runInWorker(module: WebAssembly.Module, request: RunRequest): Promise<RunResult> {
  return new Promise((resolve, reject) => {
    const worker = new Worker(new URL("./worker.ts", import.meta.url), { type: "module" });
    const timer = setTimeout(() => {
      worker.terminate();
      resolve({ stdout: "", stderr: "", status: null, stopped: `stopped after ${TIME_LIMIT_MS / 1000} seconds: the program may never end`, files: {} });
    }, TIME_LIMIT_MS);
    worker.onmessage = (event: MessageEvent<{ ok: true; result: RunResult } | { ok: false; error: string }>) => {
      clearTimeout(timer);
      worker.terminate();
      if (event.data.ok) resolve(event.data.result);
      else reject(new Error(event.data.error));
    };
    worker.onerror = (event) => {
      clearTimeout(timer);
      worker.terminate();
      reject(new Error(event.message));
    };
    worker.postMessage({ module, ...request });
  });
}
