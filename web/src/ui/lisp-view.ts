import { sameOutcome, type GoldenCase, type Outcome } from "../core/golden";
import type { Runtime } from "../core/runtime";
import type { RunResult } from "../core/wasi";
import { Combobox } from "./combobox";
import { h, isRunning, setRunning } from "./dom";
import { CodeEditor } from "./editor";
import type { Choice } from "./keys";
import { renderOutcome, renderPending, runFailed } from "./outcome";

type Verdict = { kind: "same" | "diff" | "purpose" | "edited"; text: string };

const BADGES: Record<Verdict["kind"], string> = { same: "Same output", diff: "Differs", purpose: "Differs on purpose", edited: "Edited" };

const GROUPS: [string, (name: string) => boolean][] = [
  ["The subject's examples", (name) => name.startsWith("subject-")],
  ["Errors", (name) => name.startsWith("error-")],
  ["More of Chez Scheme", (name) => !name.startsWith("subject-") && !name.startsWith("error-") && !name.startsWith("difference-")],
  ["Different on purpose", (name) => name.startsWith("difference-")],
];

/** The programs of the suite as choices, group by group, each under its short name. */
export function programChoices(cases: readonly GoldenCase[]): Choice[] {
  return GROUPS.flatMap(([group, belongs]) => cases.filter((c) => belongs(c.name)).map((c) => ({ value: c.name, label: c.name.replace(/^(subject|difference)-/, ""), group })));
}

const toOutcome = (result: RunResult): Outcome | null => (result.status === null ? null : { stdout: result.stdout, stderr: result.stderr, status: result.status });

/** How GLaDOS's run compares with Chez's recording of the same program. */
export function verdictOf(chosen: GoldenCase, edited: boolean, glados: Outcome | null): Verdict {
  if (edited) return { kind: "edited", text: "Chez Scheme's recording is of the program as it is in the suite. Choose it again to compare." };
  if (glados === null) return { kind: "diff", text: "GLaDOS did not finish this run." };
  if (chosen.difference !== null) {
    return sameOutcome(glados, chosen.difference.glados)
      ? { kind: "purpose", text: `Different on purpose: ${chosen.difference.reason}` }
      : { kind: "diff", text: "Different from what GLaDOS is expected to print here." };
  }
  return sameOutcome(glados, chosen.chez)
    ? { kind: "same", text: "Identical: the same standard output, error output and exit status as Chez Scheme." }
    : { kind: "diff", text: "Different from Chez Scheme." };
}

/** Part 1's playground: a program of the comparison suite, GLaDOS's run, Chez's recording. */
export class LispView {
  readonly element: HTMLElement;
  private readonly picker: Combobox<Choice>;
  private readonly editor: CodeEditor;
  private readonly runButton: HTMLButtonElement;
  private readonly verdict: HTMLElement;
  private readonly ours: HTMLElement;
  private readonly theirs: HTMLElement;
  private chosen: GoldenCase;

  constructor(
    private readonly runtime: Runtime,
    private readonly cases: GoldenCase[],
    recordedBy: string,
  ) {
    const first = cases[0];
    if (first === undefined) throw new Error("the comparison suite is empty");
    this.chosen = first;
    this.picker = new Combobox({ id: "lisp-program", label: "Program", noun: { one: "program", many: "programs" }, choices: programChoices(cases), onPick: (name) => this.choose(name) });
    this.editor = new CodeEditor({ id: "lisp-source", label: "The program, in part 1's LISP", indent: 2, minLines: 6, maxLines: 22, numbers: true, onRun: () => void this.run(), onInput: () => this.compare(null) });
    this.runButton = h("button", { class: "button button--primary play__run", type: "button" }, "Run");
    this.runButton.addEventListener("click", () => void this.run());
    this.verdict = h("p", { class: "verdict", "aria-live": "polite" });
    this.ours = h("div", { class: "compare__side" }, renderPending("GLaDOS, here, in WebAssembly"));
    this.theirs = h("div", { class: "compare__side" }, renderOutcome("Chez Scheme 10, recorded in CI", first.chez));
    this.element = h(
      "div",
      { class: "lisp" },
      h("div", { class: "play__controls" }, this.picker.element, this.runButton),
      this.editor.element,
      h("div", { class: "compare" }, this.verdict, h("div", { class: "compare__sides" }, this.ours, this.theirs)),
      h("p", { class: "play__note" }, `Chez Scheme's outputs were recorded by CI: ${recordedBy}, through tests/golden/driver.ss, which stops at the first error and words Chez's own message in the subject's format.`),
    );
    this.choose(first.name);
  }

  private choose(name: string): void {
    const found = this.cases.find((c) => c.name === name);
    if (found === undefined) return;
    this.chosen = found;
    this.picker.value = name;
    this.editor.value = found.source;
    void this.run();
  }

  private edited(): boolean {
    return this.editor.value !== this.chosen.source;
  }

  private compare(glados: Outcome | null): void {
    const v = this.edited() ? verdictOf(this.chosen, true, null) : glados === null ? null : verdictOf(this.chosen, false, glados);
    this.verdict.dataset.kind = v?.kind ?? "";
    this.verdict.replaceChildren(...(v === null ? [] : [h("span", { class: `badge badge--${v.kind}` }, BADGES[v.kind]), h("span", { class: "verdict__text" }, v.text)]));
    this.theirs.replaceChildren(
      this.edited()
        ? h("div", { class: "outcome outcome--muted" }, h("p", { class: "outcome__label" }, h("span", {}, "Chez Scheme 10, recorded in CI")), h("p", { class: "play__note" }, "No recording of this version of the program."))
        : renderOutcome("Chez Scheme 10, recorded in CI", this.chosen.chez),
    );
  }

  async run(): Promise<void> {
    if (isRunning(this.runButton)) return;
    setRunning(this.runButton, true);
    this.element.setAttribute("aria-busy", "true");
    const result = await this.runtime.run({ args: ["glados", "--lisp"], stdin: this.editor.value, files: {} }).catch(runFailed);
    this.ours.replaceChildren(renderOutcome("GLaDOS, here, in WebAssembly", result));
    this.compare(toOutcome(result));
    setRunning(this.runButton, false);
    this.element.removeAttribute("aria-busy");
  }
}
