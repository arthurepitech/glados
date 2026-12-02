/**
 * The code editors: a text area with line numbers that grows with its text up to a height,
 * then scrolls. Tab indents and Shift+Tab outdents the lines of the selection, since part 2
 * reads blocks from indentation; Escape then Tab leaves the editor, as the hint under it says
 * (the pattern for code editors that keep Tab). Ctrl+Enter, or Command+Enter, runs the program.
 */
import { h } from "./dom";

export interface Edit {
  /** The text that replaces [from, to), and the selection after it. */
  from: number;
  to: number;
  text: string;
  start: number;
  end: number;
}

const lineStart = (value: string, at: number): number => value.lastIndexOf("\n", at - 1) + 1;

function lineEnd(value: string, at: number): number {
  const end = value.indexOf("\n", at);
  return end < 0 ? value.length : end;
}

/**
 * The edit Tab or Shift+Tab makes. A caret alone indents to the next stop of UNIT columns; a
 * selection indents or outdents each line it touches, blank lines left as they are.
 */
export function indentEdit(value: string, start: number, end: number, unit: number, outdent: boolean): Edit {
  if (!outdent && start === end) {
    const width = unit - ((start - lineStart(value, start)) % unit);
    const spaces = " ".repeat(width);
    return { from: start, to: end, text: spaces, start: start + width, end: start + width };
  }
  const from = lineStart(value, start);
  const last = end > start && value[end - 1] === "\n" ? end - 1 : end;
  const to = lineEnd(value, last);
  let shiftStart = 0;
  let shiftEnd = 0;
  let offset = from;
  const lines = value.slice(from, to).split("\n");
  const changed = lines.map((line) => {
    const lineAt = offset;
    offset += line.length + 1;
    if (!outdent) {
      if (line.trim() === "") return line;
      if (lineAt <= start) shiftStart = lineAt === start && start !== end ? 0 : unit;
      if (lineAt <= end) shiftEnd += unit;
      return " ".repeat(unit) + line;
    }
    const spaces = line.length - line.replace(/^ +/, "").length;
    const removed = Math.min(spaces, spaces % unit === 0 ? unit : spaces % unit);
    if (lineAt <= start) shiftStart = -Math.min(removed, start - lineAt);
    if (lineAt <= end) shiftEnd -= Math.min(removed, Math.max(0, end - lineAt));
    return line.slice(removed);
  });
  return { from, to, text: changed.join("\n"), start: Math.max(from, start + shiftStart), end: Math.max(from, end + shiftEnd) };
}

interface EditorConfig {
  id: string;
  /** The accessible name of the text area, when no visible label names it. */
  label?: string;
  /** Columns of one indentation step; 0 leaves Tab to move the focus, as in a plain field. */
  indent: number;
  minLines: number;
  maxLines: number;
  numbers: boolean;
  onRun?: () => void;
  onInput?: () => void;
}

export class CodeEditor {
  readonly element: HTMLElement;
  readonly textarea: HTMLTextAreaElement;
  private readonly gutter: HTMLElement | null;
  private escaped = false;

  constructor(private readonly config: EditorConfig) {
    const hintId = `${config.id}-hint`;
    this.textarea = h("textarea", {
      class: "code__input",
      id: config.id,
      wrap: "off",
      spellcheck: "false",
      autocapitalize: "off",
      autocomplete: "off",
      ...(config.label === undefined ? {} : { "aria-label": config.label }),
      ...(config.indent > 0 ? { "aria-describedby": hintId } : {}),
    });
    this.gutter = config.numbers ? h("pre", { class: "code__gutter", "aria-hidden": "true" }) : null;
    const key = (name: string) => h("kbd", {}, name);
    const run = config.onRun === undefined ? [] : [" ", key("Ctrl"), "+", key("Enter"), " runs the program."];
    const hint =
      config.indent > 0
        ? h("p", { class: "code__hint", id: hintId }, key("Tab"), " indents, ", key("Shift"), "+", key("Tab"), " outdents. To leave the editor, press ", key("Esc"), " then ", key("Tab"), ".", ...run)
        : null;
    this.element = h("div", { class: "code" }, h("div", { class: config.numbers ? "code__frame code__frame--numbered" : "code__frame" }, this.gutter, this.textarea), hint);
    this.textarea.addEventListener("keydown", (event) => this.onKey(event));
    this.textarea.addEventListener("input", () => {
      this.fit();
      config.onInput?.();
    });
    this.textarea.addEventListener("scroll", () => {
      if (this.gutter !== null) this.gutter.scrollTop = this.textarea.scrollTop;
    });
    this.fit();
  }

  get value(): string {
    return this.textarea.value;
  }

  set value(text: string) {
    this.textarea.value = text;
    this.fit();
  }

  /** As many rows as lines, between the minimum and the maximum; the numbers follow. */
  private fit(): void {
    const lines = this.textarea.value.split("\n").length;
    this.textarea.rows = Math.max(this.config.minLines, Math.min(this.config.maxLines, lines));
    if (this.gutter !== null) this.gutter.textContent = Array.from({ length: lines }, (_, i) => String(i + 1)).join("\n");
  }

  private onKey(event: KeyboardEvent): void {
    if (event.key === "Enter" && (event.ctrlKey || event.metaKey) && this.config.onRun !== undefined) {
      event.preventDefault();
      this.config.onRun();
      return;
    }
    if (event.key === "Escape") {
      this.escaped = true;
      return;
    }
    const escaped = this.escaped;
    if (event.key !== "Shift") this.escaped = false;
    if (event.key !== "Tab" || this.config.indent === 0 || escaped || event.ctrlKey || event.metaKey || event.altKey) return;
    event.preventDefault();
    const { selectionStart, selectionEnd, value } = this.textarea;
    const edit = indentEdit(value, selectionStart, selectionEnd, this.config.indent, event.shiftKey);
    if (value.slice(edit.from, edit.to) !== edit.text) this.replace(edit);
    this.textarea.setSelectionRange(edit.start, edit.end);
  }

  /** Replaces through the browser's editing, so that Undo takes the indentation back. */
  private replace(edit: Edit): void {
    this.textarea.setSelectionRange(edit.from, edit.to);
    // execCommand is the only way to edit a text area and keep the browser's undo history.
    const done = document.execCommand("insertText", false, edit.text);
    if (!done) {
      this.textarea.setRangeText(edit.text, edit.from, edit.to, "end");
      this.textarea.dispatchEvent(new Event("input", { bubbles: true }));
    }
  }
}
