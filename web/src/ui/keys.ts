/**
 * The keyboard logic of the page's components, after the WAI-ARIA Authoring Practices: pure
 * functions, tested without a browser (tests/unit/components.test.ts).
 */

type Move = "next" | "previous" | "first" | "last" | "pageNext" | "pagePrevious";

/** Tabs move with Left and Right; listboxes with Up and Down, and by pages. */
export function moveFor(key: string, axis: "horizontal" | "vertical"): Move | null {
  switch (key) {
    case "ArrowRight":
      return axis === "horizontal" ? "next" : null;
    case "ArrowLeft":
      return axis === "horizontal" ? "previous" : null;
    case "ArrowDown":
      return axis === "vertical" ? "next" : null;
    case "ArrowUp":
      return axis === "vertical" ? "previous" : null;
    case "Home":
      return "first";
    case "End":
      return "last";
    case "PageDown":
      return axis === "vertical" ? "pageNext" : null;
    case "PageUp":
      return axis === "vertical" ? "pagePrevious" : null;
    default:
      return null;
  }
}

const PAGE = 10;

/**
 * The index after a move among COUNT items. Tabs wrap around, listboxes stop at their ends.
 * With nothing active (-1), "next" starts at the first item and "previous" at the last.
 */
export function moveIndex(current: number, move: Move, count: number, wrap: boolean): number {
  if (count <= 0) return -1;
  if (move === "first") return 0;
  if (move === "last") return count - 1;
  if (current < 0 || current >= count) return move === "next" || move === "pageNext" ? 0 : count - 1;
  const step = { next: 1, previous: -1, pageNext: PAGE, pagePrevious: -PAGE }[move];
  const target = current + step;
  if (wrap && Math.abs(step) === 1) return (target + count) % count;
  return Math.min(count - 1, Math.max(0, target));
}

/** Case and accents never matter when matching what was typed. */
export const fold = (text: string): string => text.normalize("NFD").replace(/\p{M}/gu, "").toLowerCase();

/**
 * Type-ahead in a listbox: the next label starting with what was typed. The same letter typed
 * again cycles through the labels with that initial, as native lists do.
 */
export function typeAhead(labels: readonly string[], typed: string, current: number): number {
  const query = fold(typed);
  if (query === "" || labels.length === 0) return -1;
  const repeated = [...query].every((c) => c === query[0]);
  const search = repeated ? query.slice(0, 1) : query;
  const start = repeated ? current + 1 : Math.max(0, current);
  for (let k = 0; k < labels.length; k++) {
    const i = (((start + k) % labels.length) + labels.length) % labels.length;
    if (fold(labels[i] ?? "").startsWith(search)) return i;
  }
  return -1;
}

/** Characters typed in quick succession make one search; a pause starts another. */
export class TypeBuffer {
  private text = "";
  private last = Number.NEGATIVE_INFINITY;

  constructor(private readonly pauseMs = 600) {}

  push(char: string, now: number): string {
    this.text = now - this.last > this.pauseMs ? char : this.text + char;
    this.last = now;
    return this.text;
  }
}

/** One printable character without a shortcut modifier: what type-ahead listens to. */
export const isPrintable = (event: { key: string; ctrlKey: boolean; metaKey: boolean; altKey: boolean }): boolean =>
  event.key.length === 1 && event.key !== " " && !event.ctrlKey && !event.metaKey && !event.altKey;

export interface Choice {
  value: string;
  label: string;
  group?: string;
}

/** The choices whose label or group contains the typed text, in their order; all of them for no text. */
export function filterChoices<T extends Choice>(choices: readonly T[], typed: string): T[] {
  const query = fold(typed.trim());
  if (query === "") return [...choices];
  return choices.filter((c) => fold(c.label).includes(query) || fold(c.group ?? "").includes(query));
}
