import type { FunctionCode, Token, TreeNode } from "../core/explain";
import { h } from "./dom";

const place = (line: number, column: number): string => `${line}:${column}`;

export function renderTokens(tokens: Token[]): HTMLElement {
  return h(
    "table",
    { class: "table" },
    h("caption", { class: "visually-hidden" }, "Tokens"),
    h("thead", {}, h("tr", {}, h("th", { scope: "col" }, "Place"), h("th", { scope: "col" }, "Kind"), h("th", { scope: "col" }, "Text"))),
    h("tbody", {}, ...tokens.map((t) => h("tr", { class: `token token--${t.kind}` }, h("td", {}, place(t.line, t.column)), h("td", {}, t.kind), h("td", {}, h("code", {}, t.text))))),
  );
}

export function renderTree(node: TreeNode): HTMLElement {
  const item = (n: TreeNode): HTMLElement => {
    const label = h("span", { class: "tree__label" }, h("code", {}, n.label), h("span", { class: "tree__place" }, place(n.line, n.column)));
    return n.children.length === 0 ? h("li", {}, label) : h("li", {}, h("details", { open: "" }, h("summary", {}, label), h("ul", {}, ...n.children.map(item))));
  };
  return h("ul", { class: "tree", "aria-label": "Syntax tree" }, ...node.children.map(item));
}

export function renderBytecode(functions: FunctionCode[], current?: { index: number; ip: number }): HTMLElement {
  return h(
    "div",
    { class: "listing" },
    ...functions.map((f) =>
      h(
        "section",
        { class: "listing__function", "aria-label": `Function ${f.index}, ${f.name}` },
        h("h4", {}, `function ${f.index} `, h("code", {}, f.name), ` (${f.params} parameter${f.params === 1 ? "" : "s"})`),
        h("p", { class: "listing__meta" }, `locals: ${f.locals.length === 0 ? "none" : f.locals.join(", ")} · captures: ${f.captures.length === 0 ? "none" : f.captures.join(", ")}`),
        h(
          "ol",
          { class: "listing__code", start: "0", tabindex: "0", "aria-label": `Instructions of ${f.name}` },
          ...f.code.map((i, ip) =>
            h(
              "li",
              { class: current !== undefined && current.index === f.index && current.ip === ip ? "listing__line listing__line--current" : "listing__line", value: String(ip) },
              h("code", { class: "listing__op" }, i.op),
              i.note === "" ? null : h("span", { class: "listing__note" }, i.note),
            ),
          ),
        ),
      ),
    ),
  );
}

/** A bytecode file as bytes: offset, sixteen bytes in hexadecimal, then as text. */
export function renderHex(bytes: Uint8Array, limit = 4096): HTMLElement {
  const rows: string[] = [];
  for (let offset = 0; offset < Math.min(bytes.length, limit); offset += 16) {
    const slice = Array.from(bytes.subarray(offset, Math.min(offset + 16, bytes.length)));
    const hex = slice.map((b) => b.toString(16).padStart(2, "0")).join(" ");
    const text = slice.map((b) => (b >= 0x20 && b < 0x7f ? String.fromCharCode(b) : ".")).join("");
    rows.push(`${offset.toString(16).padStart(6, "0")}  ${hex.padEnd(47, " ")}  ${text}`);
  }
  if (bytes.length > limit) rows.push(`… ${bytes.length - limit} more bytes`);
  return h("pre", { class: "hex", tabindex: "0", "aria-label": "The bytecode file in hexadecimal" }, rows.join("\n"));
}
