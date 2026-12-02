import "@fontsource-variable/inter";
import "@fontsource/jetbrains-mono/latin-400.css";
import "@fontsource/jetbrains-mono/latin-700.css";
import "./styles/main.css";
import { examples } from "./core/examples";
import { formatSize } from "./core/format";
import { goldenCases, recordedBy } from "./core/golden";
import { loadRuntime } from "./core/runtime";
import { measuresOf } from "./subject/measures";
import { rulesCheck } from "./subject/recording";
import { h } from "./ui/dom";
import { LanguageView } from "./ui/language-view";
import { LispView } from "./ui/lisp-view";
import { renderRulesCheck } from "./ui/subject-check";
import { bindContents } from "./ui/toc";

/** What CI recorded on the binaries and the tests, embedded by the build of the same run when there is one. */
const recordings = import.meta.glob<unknown>("./generated/*.json", { eager: true, import: "default" });

function metric(name: string, value: string): void {
  const element = document.querySelector<HTMLElement>(`[data-metric="${name}"]`);
  if (element !== null) element.textContent = value;
}

async function start(): Promise<void> {
  const check = rulesCheck(recordings["./generated/rules.json"], import.meta.env.VITE_COMMIT);
  document.querySelector("#subject-check")?.replaceChildren(renderRulesCheck(check));
  if (check.state !== "missing") metric("parsing", String(check.recording.packages.filter((p) => p.parsing).length));
  const measures = measuresOf(recordings["./generated/tests.json"], import.meta.env.VITE_COMMIT);
  if (measures !== null) {
    metric("unit", String(measures.unit));
    metric("integration", String(measures.integration));
    metric("lines", `${measures.lines}%`);
    metric("branches", `${measures.branches} %`);
  }
  const contents = document.querySelector<HTMLElement>(".toc");
  if (contents !== null) bindContents(contents);
  const cases = goldenCases();
  metric("golden", String(cases.length));
  const roots = [document.querySelector<HTMLElement>("#lisp-app"), document.querySelector<HTMLElement>("#language-app")];
  try {
    const runtime = await loadRuntime();
    metric("wasm", formatSize(runtime.size));
    document.documentElement.dataset.wasmReadyMs = String(Math.round(runtime.readyMs));
    roots[0]?.replaceChildren(new LispView(runtime, cases, recordedBy()).element);
    roots[1]?.replaceChildren(new LanguageView(runtime, examples()).element);
  } catch (error) {
    for (const root of roots) root?.replaceChildren(h("p", { class: "play__note play__note--error" }, `GLaDOS could not start in this browser: ${error instanceof Error ? error.message : String(error)}`));
  } finally {
    for (const root of roots) root?.removeAttribute("aria-busy");
  }
}

void start();
