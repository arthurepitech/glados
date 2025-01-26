/**
 * An editable combobox that filters a list of choices in groups (WAI-ARIA Authoring Practices,
 * list autocomplete with manual selection). The field shows the choice in use; typing filters
 * the list by label or group.
 *   Down and Up open the list and move in it, Page Up and Page Down by ten, Home and End to its
 *   ends once an option is active; Enter takes the active option (or the only one left);
 *   Escape closes the list and shows the choice in use again; Tab leaves without a change.
 * A press on the field or on its button shows every choice; a press outside closes the list.
 */
import { h } from "./dom";
import { filterChoices, moveFor, moveIndex, type Choice } from "./keys";
import { Listbox } from "./listbox";

interface ComboboxConfig<T extends Choice> {
  id: string;
  label: string;
  /** What the choices are, for the button that shows them all and the status line. */
  noun: { one: string; many: string };
  choices: T[];
  onPick: (value: string) => void;
}

export class Combobox<T extends Choice> {
  readonly element: HTMLElement;
  private readonly input: HTMLInputElement;
  private readonly toggle: HTMLButtonElement;
  private readonly status: HTMLElement;
  private readonly popup: Listbox<T>;
  private current: string;

  constructor(private readonly config: ComboboxConfig<T>) {
    const listId = `${config.id}-list`;
    const labelId = `${config.id}-label`;
    this.current = config.choices[0]?.value ?? "";
    this.input = h("input", {
      class: "combo__field combo__input",
      id: config.id,
      type: "text",
      role: "combobox",
      "aria-autocomplete": "list",
      "aria-expanded": "false",
      "aria-controls": listId,
      autocomplete: "off",
      autocapitalize: "off",
      spellcheck: "false",
      enterkeyhint: "go",
    });
    this.toggle = h(
      "button",
      { class: "combo__toggle", type: "button", tabindex: "-1", "aria-label": `Show every ${config.noun.one}`, "aria-controls": listId, "aria-expanded": "false" },
      h("span", { class: "combo__chevron", "aria-hidden": "true" }),
    );
    const box = h("div", { class: "combo__box" }, this.input, this.toggle);
    this.popup = new Listbox(box, {
      id: listId,
      labelledBy: labelId,
      empty: (typed) => `No ${config.noun.one} matches “${typed.trim()}”.`,
      onPick: (index) => this.take(index),
      onDismiss: () => this.restore(),
    });
    box.append(this.popup.element);
    this.status = h("span", { class: "visually-hidden", role: "status" });
    this.element = h("div", { class: "combo combo--editable" }, h("label", { class: "combo__label", id: labelId, for: config.id }, config.label), box, this.status);
    this.toggle.addEventListener("pointerdown", (event) => event.preventDefault());
    this.toggle.addEventListener("click", () => {
      if (this.popup.isOpen) this.close();
      else this.open("");
      this.input.focus();
    });
    this.input.addEventListener("click", () => {
      if (!this.popup.isOpen) {
        this.open("");
        this.input.select();
      }
    });
    this.input.addEventListener("input", () => this.open(this.input.value));
    this.input.addEventListener("keydown", (event) => this.onKey(event));
    this.input.addEventListener("blur", () => this.restore());
    this.render();
  }

  get value(): string {
    return this.current;
  }

  set value(value: string) {
    this.current = value;
    this.render();
  }

  private labelOf(value: string): string {
    return this.config.choices.find((c) => c.value === value)?.label ?? "";
  }

  private render(): void {
    this.input.value = this.labelOf(this.current);
  }

  private open(typed: string): void {
    const shown = filterChoices(this.config.choices, typed);
    this.popup.show(shown, this.current, typed);
    if (!this.popup.isOpen) this.popup.open(this.input);
    this.setExpanded(true);
    this.input.removeAttribute("aria-activedescendant");
    const { one, many } = this.config.noun;
    this.status.textContent = typed.trim() === "" ? "" : `${shown.length} ${shown.length === 1 ? one : many}`;
  }

  private close(): void {
    if (!this.popup.isOpen) return;
    this.popup.close();
    this.setExpanded(false);
    this.input.removeAttribute("aria-activedescendant");
  }

  /** Closes the list and shows the choice in use again, whatever was typed. */
  private restore(): void {
    this.close();
    this.render();
    this.status.textContent = "";
  }

  private setExpanded(open: boolean): void {
    this.input.setAttribute("aria-expanded", String(open));
    this.toggle.setAttribute("aria-expanded", String(open));
  }

  private activate(index: number): void {
    const id = this.popup.setActive(index);
    if (id === "") this.input.removeAttribute("aria-activedescendant");
    else this.input.setAttribute("aria-activedescendant", id);
  }

  private take(index: number): void {
    const chosen = this.popup.at(index);
    if (chosen === undefined) return;
    this.current = chosen.value;
    this.restore();
    this.input.focus();
    this.config.onPick(chosen.value);
  }

  private onKey(event: KeyboardEvent): void {
    const open = this.popup.isOpen;
    const listMove = open && this.popup.active >= 0 ? moveFor(event.key, "vertical") : event.key === "Home" || event.key === "End" ? null : moveFor(event.key, "vertical");
    if (event.key === "Tab") {
      this.restore();
      return;
    }
    if (listMove !== null && !event.altKey) {
      if (!open) this.open("");
      this.activate(moveIndex(this.popup.active, listMove, this.popup.size, false));
    } else if (event.altKey && event.key === "ArrowDown") {
      this.open("");
    } else if (event.altKey && event.key === "ArrowUp" && open) {
      this.close();
    } else if (event.key === "Enter" && open) {
      const index = this.popup.active >= 0 ? this.popup.active : this.popup.size === 1 ? 0 : -1;
      if (index >= 0) this.take(index);
    } else if (event.key === "Escape" && (open || this.input.value !== this.labelOf(this.current))) {
      this.restore();
      this.input.select();
    } else {
      return;
    }
    event.preventDefault();
    event.stopPropagation();
  }
}
