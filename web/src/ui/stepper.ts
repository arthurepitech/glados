import type { FunctionCode, Step } from "../core/explain";
import { h } from "./dom";
import { icon } from "./icons";
import { renderBytecode } from "./panels";

/** The virtual machine one instruction at a time: where it is, its stack, its variables. */
export class Stepper {
  readonly element: HTMLElement;
  private readonly slider: HTMLInputElement;
  private readonly counter: HTMLElement;
  private readonly view: HTMLElement;
  private index = 0;

  constructor(
    private readonly steps: Step[],
    private readonly functions: FunctionCode[],
    private readonly source: string,
    complete: boolean,
  ) {
    this.slider = h("input", { type: "range", min: "0", max: String(Math.max(0, steps.length - 1)), value: "0", class: "stepper__slider", "aria-label": "Step" });
    this.slider.addEventListener("input", () => this.show(Number(this.slider.value)));
    this.counter = h("p", { class: "stepper__counter", "aria-live": "polite" });
    this.view = h("div", { class: "stepper__view" });
    const button = (label: string, glyph: Parameters<typeof icon>[0], to: () => number) => {
      const b = h("button", { class: "button button--icon stepper__button", type: "button", "aria-label": label, title: label }, icon(glyph));
      b.addEventListener("click", () => this.show(to()));
      return b;
    };
    this.element = h(
      "div",
      { class: "stepper" },
      h(
        "div",
        { class: "stepper__controls" },
        button("First step", "first", () => 0),
        button("Previous step", "previous", () => this.index - 1),
        button("Next step", "next", () => this.index + 1),
        button("Last step", "last", () => steps.length - 1),
        this.slider,
      ),
      this.counter,
      complete ? null : h("p", { class: "play__note" }, `The trace keeps the first ${steps.length} steps; the run goes on beyond them.`),
      this.view,
    );
    this.show(0);
  }

  show(index: number): void {
    const step = this.steps[Math.max(0, Math.min(this.steps.length - 1, index))];
    if (step === undefined) return;
    this.index = this.steps.indexOf(step);
    this.slider.value = String(this.index);
    const call = step.calls[0];
    this.counter.textContent = `Step ${this.index + 1} of ${this.steps.length}${step.instruction === null ? "" : `: ${step.instruction}`}${call === undefined ? "" : ` in ${call.function}, at ${call.ip}`}`;
    const printed = this.steps.slice(0, this.index + 1).map((s) => s.printed).join("");
    const lines = this.source.split("\n");
    const sourceView = h(
      "ol",
      { class: "source", tabindex: "0", "aria-label": "The program, its current line marked" },
      ...lines.map((text, n) => h("li", { class: n + 1 === step.line ? "source__line source__line--current" : "source__line" }, h("code", {}, text === "" ? " " : text))),
    );
    const current = call === undefined ? undefined : { index: call.index, ip: call.ip };
    const shown = this.functions.filter((f) => f.index === call?.index);
    this.view.replaceChildren(
      h("section", { class: "stepper__box stepper__box--wide", "aria-label": "Source" }, h("h4", {}, "Source"), sourceView),
      h("section", { class: "stepper__box", "aria-label": "Instructions" }, h("h4", {}, "Instructions"), renderBytecode(shown, current)),
      h("section", { class: "stepper__box", "aria-label": "Stack" }, h("h4", {}, "Stack, top first"), list(step.stack, "empty")),
      h("section", { class: "stepper__box", "aria-label": "Local variables" }, h("h4", {}, "Locals"), list(step.locals.map(([n, v]) => `${n} = ${v ?? "(no value yet)"}`), "none")),
      h("section", { class: "stepper__box", "aria-label": "Calls" }, h("h4", {}, "Calls, innermost first"), list(step.calls.map((c) => `${c.function} at ${c.ip}`), "none")),
      h("section", { class: "stepper__box", "aria-label": "Globals" }, h("h4", {}, "Globals"), list(step.globals.map(([n, v]) => `${n} = ${v}`), "none yet")),
      h("section", { class: "stepper__box stepper__box--wide", "aria-label": "Output so far" }, h("h4", {}, "Output so far"), h("pre", { class: "outcome__stdout" }, printed), step.error === null ? null : h("pre", { class: "outcome__stderr" }, step.error)),
    );
    for (const selector of [".listing__line--current", ".source__line--current"]) centre(this.view.querySelector<HTMLElement>(selector));
  }
}

/** Scrolls the list holding a line so that the line is in its middle, the page left where it is. */
function centre(line: HTMLElement | null): void {
  const box = line?.parentElement;
  if (line === null || box === null || box === undefined) return;
  box.scrollTop = line.offsetTop - box.offsetTop - box.clientHeight / 2;
}

function list(items: string[], empty: string): HTMLElement {
  return items.length === 0 ? h("p", { class: "stepper__empty" }, empty) : h("ul", { class: "stepper__list" }, ...items.map((i) => h("li", {}, h("code", {}, i))));
}
