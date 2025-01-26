/**
 * The list that opens under a combobox (WAI-ARIA listbox, options in groups with headings).
 * Focus stays on the combobox: the active option is shown with aria-activedescendant. The list
 * opens below its field, or above when there is more room there, never taller than the room
 * left on screen, and closes on a press anywhere else.
 */
import type { Choice } from "./keys";
import { h } from "./dom";

const MAX_HEIGHT = 320;
const MARGIN = 8;

interface Room {
  /** Top and bottom of the field, of the visible area (below the sticky header), in pixels. */
  fieldTop: number;
  fieldBottom: number;
  viewTop: number;
  viewBottom: number;
  /** The height the list wants to show all its options. */
  wanted: number;
}

/**
 * Below the field, or above it when the list does not fit below and there is more room above;
 * never taller than the room on that side, so that it stays on screen, keyboard open or not.
 */
export function placement(room: Room): { above: boolean; maxHeight: number } {
  const below = room.viewBottom - room.fieldBottom - MARGIN * 2;
  const above = room.fieldTop - room.viewTop - MARGIN * 2;
  const wanted = Math.min(MAX_HEIGHT, room.wanted);
  const up = below < wanted && above > below;
  return { above: up, maxHeight: Math.max(0, Math.min(MAX_HEIGHT, up ? above : below)) };
}

interface ListboxConfig {
  /** The id of the listbox, named by the field's aria-controls. */
  id: string;
  labelledBy: string;
  /** Shown when no option matches. */
  empty: (typed: string) => string;
  onPick: (index: number) => void;
  onDismiss: () => void;
}

export class Listbox<T extends Choice> {
  readonly element: HTMLElement;
  active = -1;
  private shown: T[] = [];
  private readonly list: HTMLElement;
  private readonly emptyNote: HTMLElement;
  private anchor: HTMLElement | null = null;

  constructor(
    private readonly owner: HTMLElement,
    private readonly config: ListboxConfig,
  ) {
    this.list = h("div", { class: "popup__list", role: "listbox", id: config.id, "aria-labelledby": config.labelledBy, tabindex: "-1" });
    this.emptyNote = h("p", { class: "popup__empty", role: "status", hidden: "" });
    this.element = h("div", { class: "popup", hidden: "" }, this.list, this.emptyNote);
    // The field keeps the focus: a press in the list must not blur it.
    this.element.addEventListener("pointerdown", (event) => event.preventDefault());
    this.list.addEventListener("click", (event) => {
      const index = this.indexOf(event.target);
      if (index >= 0) config.onPick(index);
    });
    this.list.addEventListener("pointermove", (event) => {
      const index = this.indexOf(event.target);
      if (index >= 0 && index !== this.active) this.setActive(index, false);
    });
  }

  get isOpen(): boolean {
    return !this.element.hidden;
  }

  get size(): number {
    return this.shown.length;
  }

  labels(): string[] {
    return this.shown.map((c) => c.label);
  }

  at(index: number): T | undefined {
    return this.shown[index];
  }

  /** Shows these options, in groups when they have one; CURRENT, the value in use, is checked. */
  show(options: T[], current: string | null, typed = ""): void {
    this.shown = options;
    this.active = -1;
    const option = (c: T, index: number) =>
      h("div", { class: c.value === current ? "option option--current" : "option", role: "option", id: `${this.config.id}-${index}`, "data-index": String(index), "aria-selected": "false" }, c.label);
    const children: HTMLElement[] = [];
    let group: HTMLElement | null = null;
    for (const [index, c] of options.entries()) {
      if (c.group === undefined) {
        group = null;
        children.push(option(c, index));
        continue;
      }
      if (group === null || group.dataset.group !== c.group) {
        const headingId = `${this.config.id}-group-${children.length}`;
        group = h("div", { class: "popup__group", role: "group", "aria-labelledby": headingId, "data-group": c.group }, h("div", { class: "popup__heading", role: "presentation", id: headingId }, c.group));
        children.push(group);
      }
      group.append(option(c, index));
    }
    this.list.replaceChildren(...children);
    this.list.hidden = options.length === 0;
    this.emptyNote.textContent = options.length === 0 ? this.config.empty(typed) : "";
    this.emptyNote.hidden = options.length > 0;
    if (this.isOpen) this.place();
  }

  /** Makes an option active and returns its id, for the field's aria-activedescendant ("" for none). */
  setActive(index: number, scroll = true): string {
    this.list.querySelector('[aria-selected="true"]')?.setAttribute("aria-selected", "false");
    this.active = index;
    const element = index >= 0 ? this.list.querySelector<HTMLElement>(`[data-index="${index}"]`) : null;
    if (element === null) return "";
    element.setAttribute("aria-selected", "true");
    if (scroll) this.reveal(element);
    return element.id;
  }

  open(anchor: HTMLElement): void {
    this.anchor = anchor;
    this.element.hidden = false;
    this.place();
    document.addEventListener("pointerdown", this.onOutside, true);
    window.addEventListener("resize", this.onMove);
    window.addEventListener("scroll", this.onMove, { passive: true });
    window.visualViewport?.addEventListener("resize", this.onMove);
  }

  close(): void {
    this.element.hidden = true;
    this.anchor = null;
    document.removeEventListener("pointerdown", this.onOutside, true);
    window.removeEventListener("resize", this.onMove);
    window.removeEventListener("scroll", this.onMove);
    window.visualViewport?.removeEventListener("resize", this.onMove);
  }

  private place(): void {
    if (this.anchor === null) return;
    const field = this.anchor.getBoundingClientRect();
    const view = window.visualViewport;
    const header = document.querySelector(".topbar")?.getBoundingClientRect().bottom ?? 0;
    this.element.style.maxHeight = "";
    const { above, maxHeight } = placement({
      fieldTop: field.top,
      fieldBottom: field.bottom,
      viewTop: Math.max(0, header),
      viewBottom: view === null ? window.innerHeight : view.offsetTop + view.height,
      wanted: this.element.scrollHeight,
    });
    this.element.classList.toggle("popup--above", above);
    this.element.style.maxHeight = `${maxHeight}px`;
  }

  private reveal(option: HTMLElement): void {
    const box = this.element;
    const top = option.offsetTop;
    const bottom = top + option.offsetHeight;
    if (top < box.scrollTop + this.headingHeight(option)) box.scrollTop = Math.max(0, top - this.headingHeight(option));
    else if (bottom > box.scrollTop + box.clientHeight) box.scrollTop = bottom - box.clientHeight;
  }

  /** Group headings stick to the top of the list: an option scrolled into view must clear them. */
  private headingHeight(option: HTMLElement): number {
    return option.parentElement?.querySelector<HTMLElement>(".popup__heading")?.offsetHeight ?? 0;
  }

  private indexOf(target: EventTarget | null): number {
    const element = target instanceof Element ? target.closest<HTMLElement>('[role="option"]') : null;
    return element === null ? -1 : Number(element.dataset.index);
  }

  private readonly onOutside = (event: PointerEvent): void => {
    if (!this.owner.isConnected) return this.close();
    if (!(event.target instanceof Node) || !this.owner.contains(event.target)) this.config.onDismiss();
  };

  private readonly onMove = (): void => this.place();
}
