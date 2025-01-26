/**
 * Tabs (WAI-ARIA Authoring Practices, automatic activation): one tab stop; Left and Right move
 * to the previous and next tab, wrapping around, Home and End to the first and the last. Each
 * tab controls its own panel, and the panel of the selected tab is the only one shown.
 */
import { h } from "./dom";
import { moveFor, moveIndex } from "./keys";

interface TabsConfig<K extends string> {
  id: string;
  label: string;
  tabs: { key: K; label: string }[];
  /** Fills the panel of the tab just selected. */
  onShow: (key: K, panel: HTMLElement) => void;
}

export class Tabs<K extends string> {
  readonly list: HTMLElement;
  readonly panels: HTMLElement;
  private readonly buttons = new Map<K, HTMLButtonElement>();
  private readonly panel = new Map<K, HTMLElement>();
  private current: K;

  constructor(private readonly config: TabsConfig<K>) {
    const first = config.tabs[0];
    if (first === undefined) throw new Error("tabs without a tab");
    this.current = first.key;
    this.list = h("div", { class: "tabs", role: "tablist", "aria-label": config.label });
    this.panels = h("div", { class: "tabs__panels" });
    for (const { key, label } of config.tabs) {
      const tabId = `${config.id}-tab-${key}`;
      const panelId = `${config.id}-panel-${key}`;
      const button = h("button", { class: "tabs__tab", type: "button", role: "tab", id: tabId, "aria-controls": panelId }, label);
      button.addEventListener("click", () => this.select(key));
      this.buttons.set(key, button);
      this.list.append(button);
      const panel = h("div", { class: "tabs__panel", role: "tabpanel", id: panelId, "aria-labelledby": tabId, tabindex: "0" });
      this.panel.set(key, panel);
      this.panels.append(panel);
    }
    this.list.addEventListener("keydown", (event) => this.onKey(event));
    this.select(first.key);
  }

  get selected(): K {
    return this.current;
  }

  select(key: K, focus = false): void {
    this.current = key;
    for (const [name, button] of this.buttons) {
      const on = name === key;
      button.setAttribute("aria-selected", String(on));
      button.tabIndex = on ? 0 : -1;
      const panel = this.panel.get(name);
      if (panel !== undefined) panel.hidden = !on;
    }
    const button = this.buttons.get(key);
    if (focus) button?.focus();
    button?.scrollIntoView({ block: "nearest", inline: "nearest" });
    const panel = this.panel.get(key);
    if (panel !== undefined) this.config.onShow(key, panel);
  }

  /** Fills the panel of the selected tab again, after a run. */
  refresh(): void {
    const panel = this.panel.get(this.current);
    if (panel !== undefined) this.config.onShow(this.current, panel);
  }

  private onKey(event: KeyboardEvent): void {
    const move = moveFor(event.key, "horizontal");
    if (move === null) return;
    event.preventDefault();
    const keys = this.config.tabs.map((t) => t.key);
    const next = keys[moveIndex(keys.indexOf(this.current), move, keys.length, true)];
    if (next !== undefined) this.select(next, true);
  }
}
