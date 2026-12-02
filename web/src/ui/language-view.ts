import type { Example } from "../core/examples";
import { parseExplanation, type Explanation } from "../core/explain";
import type { Runtime } from "../core/runtime";
import { h } from "./dom";
import { renderOutcome, runFailed } from "./outcome";
import { renderBytecode, renderHex, renderTokens, renderTree } from "./panels";
import { Stepper } from "./stepper";

const SOURCE = "program.gld";
const BYTECODE = "program.gbc";

type Tab = "steps" | "tokens" | "tree" | "bytecode" | "file";
const TABS: [Tab, string][] = [
  ["steps", "Step by step"],
  ["tokens", "Tokens"],
  ["tree", "Syntax tree"],
  ["bytecode", "Bytecode"],
  ["file", "Bytecode file"],
];

/** Part 2's playground: a program and its input, its run, and its way through each stage. */
export class LanguageView {
  readonly element: HTMLElement;
  private readonly select: HTMLSelectElement;
  private readonly editor: HTMLTextAreaElement;
  private readonly input: HTMLTextAreaElement;
  private readonly runButton: HTMLButtonElement;
  private readonly outcome: HTMLElement;
  private readonly tabs = new Map<Tab, HTMLButtonElement>();
  private readonly panel: HTMLElement;
  private tab: Tab = "steps";
  private explanation: Explanation | null = null;
  private file: Uint8Array | null = null;
  private ranSource = "";

  constructor(
    private readonly runtime: Runtime,
    private readonly examples: Example[],
  ) {
    this.select = h("select", { id: "language-program", class: "select" }, ...examples.map((e) => h("option", { value: e.name }, `${e.name}.gld`)));
    this.select.addEventListener("change", () => this.choose(this.select.value));
    this.editor = h("textarea", { class: "editor", id: "language-source", rows: "14", spellcheck: "false", autocapitalize: "off", autocomplete: "off", "aria-label": "The program, in the GLaDOS language" });
    this.editor.addEventListener("keydown", (event) => indentWithTab(event, this.editor));
    this.input = h("textarea", { class: "editor editor--input", id: "language-input", rows: "2", spellcheck: "false", autocapitalize: "off" });
    this.runButton = h("button", { class: "button button--primary", type: "button" }, "Run");
    this.runButton.addEventListener("click", () => void this.run());
    this.outcome = h("div", { class: "language__outcome" });
    const tablist = h("div", { class: "tabs", role: "tablist", "aria-label": "Stages" });
    for (const [tab, label] of TABS) {
      const button = h("button", { class: "tabs__tab", type: "button", role: "tab", id: `tab-${tab}`, "aria-controls": "language-panel" }, label);
      button.addEventListener("click", () => this.show(tab));
      button.addEventListener("keydown", (event) => this.moveTab(event, tab));
      this.tabs.set(tab, button);
      tablist.append(button);
    }
    this.panel = h("div", { class: "tabs__panel", id: "language-panel", role: "tabpanel", tabindex: "0" });
    this.element = h(
      "div",
      { class: "language" },
      h("div", { class: "play__controls" }, h("div", { class: "field" }, h("label", { for: "language-program" }, "Example"), this.select), this.runButton),
      this.editor,
      h("div", { class: "field field--block" }, h("label", { for: "language-input" }, "Standard input, read by input()"), this.input),
      this.outcome,
      tablist,
      this.panel,
    );
    const first = examples[0];
    if (first !== undefined) this.choose(first.name);
  }

  private choose(name: string): void {
    const example = this.examples.find((e) => e.name === name);
    if (example === undefined) return;
    this.select.value = name;
    this.editor.value = example.source;
    this.input.value = example.input;
    void this.run();
  }

  async run(): Promise<void> {
    this.runButton.disabled = true;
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
    this.show(this.tab);
    this.runButton.disabled = false;
    this.element.removeAttribute("aria-busy");
  }

  private show(tab: Tab): void {
    this.tab = tab;
    for (const [name, button] of this.tabs) {
      button.setAttribute("aria-selected", String(name === tab));
      button.tabIndex = name === tab ? 0 : -1;
    }
    this.panel.setAttribute("aria-labelledby", `tab-${tab}`);
    this.panel.replaceChildren(...this.content(tab).filter((child): child is HTMLElement => child !== null));
  }

  private content(tab: Tab): (HTMLElement | null)[] {
    const e = this.explanation;
    if (e === null) return [h("p", { class: "play__note" }, "Run a program to see it here.")];
    const stopped = e.error === null ? null : h("p", { class: "play__note play__note--error" }, `This stage is not reached: ${e.error.text}`);
    switch (tab) {
      case "tokens":
        return [h("p", { class: "play__note" }, "The lexer's tokens: NEWLINE ends a statement, INDENT and DEDENT open and close a block, as the layout gives them."), renderTokens(e.tokens)];
      case "tree":
        return e.tree === null ? [stopped] : [h("p", { class: "play__note" }, "The parser's tree, after the fixities have grouped the operators and the sugar is gone."), renderTree(e.tree)];
      case "bytecode":
        return e.functions === null ? [stopped] : [h("p", { class: "play__note" }, "The compiler's output: one list of instructions per function, the top level first."), renderBytecode(e.functions)];
      case "steps":
        return e.steps === null || e.functions === null ? [stopped] : [new Stepper(e.steps, e.functions, this.ranSource, e.complete).element];
      case "file":
        return this.file === null
          ? [stopped ?? h("p", { class: "play__note" }, "The program could not be compiled.")]
          : [h("p", { class: "play__note" }, `./glados --compile ${BYTECODE} ${SOURCE} wrote ${this.file.length} bytes: the magic GLADOS, the format version, then the constants, the global names and the functions. glados-vm reads them back and verifies them before running.`), renderHex(this.file)];
    }
  }

  private moveTab(event: KeyboardEvent, from: Tab): void {
    const order = TABS.map(([tab]) => tab);
    const index = order.indexOf(from);
    const next = event.key === "ArrowRight" ? order[(index + 1) % order.length] : event.key === "ArrowLeft" ? order[(index + order.length - 1) % order.length] : undefined;
    if (next === undefined) return;
    event.preventDefault();
    this.show(next);
    this.tabs.get(next)?.focus();
  }
}

/** Tab in the editor indents by four spaces, as the language wants; Escape then Tab leaves it. */
function indentWithTab(event: KeyboardEvent, editor: HTMLTextAreaElement): void {
  if (event.key !== "Tab" || event.shiftKey || editor.dataset.escaped === "true") {
    if (event.key === "Escape") editor.dataset.escaped = "true";
    else if (event.key !== "Tab") editor.dataset.escaped = "false";
    return;
  }
  event.preventDefault();
  const { selectionStart, selectionEnd, value } = editor;
  editor.value = `${value.slice(0, selectionStart)}    ${value.slice(selectionEnd)}`;
  editor.selectionStart = editor.selectionEnd = selectionStart + 4;
}
