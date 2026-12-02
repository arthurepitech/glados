/**
 * A select-only combobox (WAI-ARIA Authoring Practices), drawn like the page's other fields.
 *   closed: Down, Up, Enter, Space, Home, End or a letter open the list
 *   open:   Up, Down, Home, End, Page Up and Page Down move; Enter, Space or Tab choose;
 *           Escape closes without a change; letters jump to the next matching option
 * A press outside the list closes it; the focus stays on the field throughout.
 */
import { h } from "./dom";
import { TypeBuffer, isPrintable, moveFor, moveIndex, typeAhead, type Choice } from "./keys";
import { Listbox } from "./listbox";

interface SelectConfig {
  id: string;
  label: string;
  choices: Choice[];
  onChange: (value: string) => void;
}

export class Select {
  readonly element: HTMLElement;
  private readonly field: HTMLElement;
  private readonly shown: HTMLElement;
  private readonly popup: Listbox<Choice>;
  private readonly typed = new TypeBuffer();
  private current: string;

  constructor(private readonly config: SelectConfig) {
    const labelId = `${config.id}-label`;
    const listId = `${config.id}-list`;
    this.current = config.choices[0]?.value ?? "";
    this.shown = h("span", { class: "combo__value" });
    this.field = h(
      "div",
      { class: "combo__field", role: "combobox", id: config.id, tabindex: "0", "aria-haspopup": "listbox", "aria-expanded": "false", "aria-controls": listId, "aria-labelledby": labelId },
      this.shown,
      h("span", { class: "combo__chevron", "aria-hidden": "true" }),
    );
    const box = h("div", { class: "combo__box" }, this.field);
    this.popup = new Listbox(box, {
      id: listId,
      labelledBy: labelId,
      empty: () => "",
      onPick: (index) => this.choose(index),
      onDismiss: () => this.close(),
    });
    box.append(this.popup.element);
    const label = h("span", { class: "combo__label", id: labelId }, config.label);
    label.addEventListener("click", () => this.field.focus());
    this.element = h("div", { class: "combo" }, label, box);
    this.field.addEventListener("click", () => (this.popup.isOpen ? this.close() : this.open(this.currentIndex())));
    this.field.addEventListener("keydown", (event) => this.onKey(event));
    this.field.addEventListener("blur", () => this.close());
    this.render();
  }

  get value(): string {
    return this.current;
  }

  set value(value: string) {
    this.current = value;
    this.render();
  }

  private render(): void {
    this.shown.textContent = this.config.choices.find((c) => c.value === this.current)?.label ?? "";
  }

  private currentIndex(): number {
    return this.config.choices.findIndex((c) => c.value === this.current);
  }

  private open(active: number): void {
    this.popup.show(this.config.choices, this.current);
    this.popup.open(this.field);
    this.field.setAttribute("aria-expanded", "true");
    this.activate(active < 0 ? 0 : active);
  }

  private close(): void {
    if (!this.popup.isOpen) return;
    this.popup.close();
    this.field.setAttribute("aria-expanded", "false");
    this.field.removeAttribute("aria-activedescendant");
  }

  private activate(index: number): void {
    const id = this.popup.setActive(index);
    if (id === "") this.field.removeAttribute("aria-activedescendant");
    else this.field.setAttribute("aria-activedescendant", id);
  }

  private choose(index: number): void {
    const chosen = this.popup.at(index);
    this.close();
    this.field.focus();
    if (chosen === undefined || chosen.value === this.current) return;
    this.value = chosen.value;
    this.config.onChange(chosen.value);
  }

  private onKey(event: KeyboardEvent): void {
    const open = this.popup.isOpen;
    const active = open ? this.popup.active : this.currentIndex();
    const count = this.config.choices.length;
    if (isPrintable(event)) {
      const found = typeAhead(
        this.config.choices.map((c) => c.label),
        this.typed.push(event.key, event.timeStamp),
        active,
      );
      if (found >= 0) {
        if (open) this.activate(found);
        else this.open(found);
      }
      event.preventDefault();
      return;
    }
    if (!open) {
      if (event.key === "Enter" || event.key === " " || event.key === "ArrowDown") this.open(active);
      else if (event.key === "ArrowUp") this.open(event.altKey ? active : 0);
      else if (event.key === "Home") this.open(0);
      else if (event.key === "End") this.open(count - 1);
      else return;
      event.preventDefault();
      return;
    }
    const move = moveFor(event.key, "vertical");
    if (event.key === "Tab") {
      this.choose(active);
      return;
    }
    if (move !== null && !(event.altKey && event.key === "ArrowUp")) this.activate(moveIndex(active, move, count, false));
    else if (event.key === "Enter" || event.key === " " || (event.altKey && event.key === "ArrowUp")) this.choose(active);
    else if (event.key === "Escape") this.close();
    else return;
    event.preventDefault();
    event.stopPropagation();
  }
}
