import type { Example } from "../core/examples";
import { parseExplanation, type Explanation } from "../core/explain";
import type { Runtime } from "../core/runtime";
import { h, isRunning, setRunning } from "./dom";
import { CodeEditor } from "./editor";
import { renderOutcome, renderPending, runFailed } from "./outcome";
import { renderBytecode, renderHex, renderTokens, renderTree } from "./panels";
import { Select } from "./select";
import { Stepper } from "./stepper";
import { Tabs } from "./tabs";

const SOURCE = "program.gld";
const BYTECODE = "program.gbc";

type Stage = "steps" | "tokens" | "tree" | "bytecode" | "file";

const STAGES: { key: Stage; label: string; empty: string }[] = [
  { key: "steps", label: "Step by step", empty: "Run the program to follow the virtual machine, one instruction at a time." },
  { key: "tokens", label: "Tokens", empty: "Run the program to see the tokens of the lexer." },
  { key: "tree", label: "Syntax tree", empty: "Run the program to see the tree of the parser." },
  { key: "bytecode", label: "Bytecode", empty: "Run the program to see the instructions of the compiler." },
  { key: "file", label: "Bytecode file", empty: "Run the program to see the file glados --compile writes." },
];

const note = (text: string) => h("p", { class: "play__note" }, text);

/** A stage the program does not reach: where it stopped, and why. */
const notReached = (e: Explanation) =>
  e.error === null ? note("The program could not be compiled.") : h("div", { class: "notice notice--error" }, h("p", { class: "notice__title" }, `Not reached: the ${e.error.stage === "syntax" ? "parser" : "compiler"} stopped first`), h("pre", { class: "notice__text" }, e.error.text));

/** Part 2's playground: a program and its input, its run, and its way through each stage. */
export class LanguageView {
  readonly element: HTMLElement;
  private readonly picker: Select;
  private readonly editor: CodeEditor;
  private readonly input: CodeEditor;
  private readonly runButton: HTMLButtonElement;
  private readonly outcome: HTMLElement;
  private readonly stale: HTMLElement;
  private readonly tabs: Tabs<Stage>;
  private explanation: Explanation | null = null;
  private file: Uint8Array | null = null;
  private ranSource: string | null = null;

  constructor(
    private readonly runtime: Runtime,
    private readonly examples: Example[],
  ) {
    this.picker = new Select({ id: "language-program", label: "Example", choices: examples.map((e) => ({ value: e.name, label: `${e.name}.gld` })), onChange: (name) => this.choose(name) });
    this.editor = new CodeEditor({ id: "language-source", label: "The program, in the GLaDOS language", indent: 4, minLines: 8, maxLines: 26, numbers: true, onRun: () => void this.run(), onInput: () => this.markStale() });
    this.input = new CodeEditor({ id: "language-input", indent: 0, minLines: 2, maxLines: 8, numbers: false, onRun: () => void this.run() });
    this.runButton = h("button", { class: "button button--primary play__run", type: "button" }, "Run");
    this.runButton.addEventListener("click", () => void this.run());
    this.outcome = h("div", { class: "language__outcome" }, renderPending(`./glados ${SOURCE}`));
    this.stale = h("p", { class: "notice notice--warn", role: "status", hidden: "" }, "The program has changed since this run: run it again to update its stages.");
    this.tabs = new Tabs({ id: "stages", label: "Stages of the program", tabs: STAGES, onShow: (stage, panel) => panel.replaceChildren(...this.content(stage)) });
    this.element = h(
      "div",
      { class: "language" },
      h("div", { class: "play__controls" }, this.picker.element, this.runButton),
      this.editor.element,
      h("div", { class: "field" }, h("label", { class: "field__label", for: "language-input" }, "Standard input, read by input()"), this.input.element),
      this.outcome,
      h("div", { class: "stages" }, this.tabs.list, this.stale, this.tabs.panels),
    );
    const first = examples[0];
    if (first !== undefined) this.choose(first.name);
  }

  private choose(name: string): void {
    const example = this.examples.find((e) => e.name === name);
    if (example === undefined) return;
    this.picker.value = name;
    this.editor.value = example.source;
    this.input.value = example.input;
    void this.run();
  }

  private markStale(): void {
    this.stale.hidden = this.ranSource === null || this.editor.value === this.ranSource;
  }

  async run(): Promise<void> {
    if (isRunning(this.runButton)) return;
    setRunning(this.runButton, true);
    this.element.setAttribute("aria-busy", "true");
    const source = this.editor.value;
    const request = (args: string[]) => ({ args: ["glados", ...args], stdin: this.input.value, files: { [SOURCE]: source } });
    const [ran, explained, compiled] = await Promise.all([
      this.runtime.run(request([SOURCE])).catch(runFailed),
      this.runtime.run(request(["--explain", SOURCE])).catch(runFailed),
      this.runtime.run({ ...request(["--compile", BYTECODE, SOURCE]), stdin: "" }).catch(runFailed),
    ]);
    this.ranSource = source;
    this.outcome.replaceChildren(renderOutcome(`./glados ${SOURCE}`, ran));
    this.explanation = parseExplanation(explained.stdout);
    this.file = compiled.status === 0 ? (compiled.files[BYTECODE] ?? null) : null;
    this.markStale();
    this.tabs.refresh();
    setRunning(this.runButton, false);
    this.element.removeAttribute("aria-busy");
  }

  private content(stage: Stage): HTMLElement[] {
    const e = this.explanation;
    if (e === null) return [h("p", { class: "empty" }, STAGES.find((s) => s.key === stage)?.empty ?? "")];
    switch (stage) {
      case "tokens":
        return e.tokens.length === 0 && e.error !== null
          ? [notReached(e)]
          : [note("The lexer's tokens: NEWLINE ends a statement, INDENT and DEDENT open and close a block, as the layout gives them."), renderTokens(e.tokens)];
      case "tree":
        return e.tree === null ? [notReached(e)] : [note("The parser's tree, after the fixities have grouped the operators and the sugar is gone."), renderTree(e.tree)];
      case "bytecode":
        return e.functions === null ? [notReached(e)] : [note("The compiler's output: one list of instructions per function, the top level first."), renderBytecode(e.functions)];
      case "steps":
        return e.steps === null || e.functions === null ? [notReached(e)] : [new Stepper(e.steps, e.functions, this.ranSource ?? "", e.complete).element];
      case "file":
        return this.file === null
          ? [notReached(e)]
          : [note(`./glados --compile ${BYTECODE} ${SOURCE} wrote ${this.file.length} bytes: the magic GLADOS, the format version, then the constants, the global names and the functions. glados-vm reads them back and verifies them before running.`), renderHex(this.file)];
    }
  }
}
