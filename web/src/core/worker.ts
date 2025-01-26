/// <reference lib="webworker" />
/**
 * One run of glados in a worker: the page compiles the module once and sends it with each
 * request, and ends the worker when a run takes too long, so the page never freezes.
 */
import { runModule, type RunRequest } from "./wasi";

interface WorkerRequest extends RunRequest {
  module: WebAssembly.Module;
}

self.onmessage = async (event: MessageEvent<WorkerRequest>) => {
  const { module, ...request } = event.data;
  try {
    self.postMessage({ ok: true, result: await runModule(module, request) });
  } catch (error) {
    self.postMessage({ ok: false, error: error instanceof Error ? error.message : String(error) });
  }
};
