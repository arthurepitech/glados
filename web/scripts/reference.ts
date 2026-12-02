/**
 * The language reference of the page: docs/language.md, the document of the repository,
 * turned into HTML at build time (marked runs in the build only; the page ships no Markdown
 * code). Tables get a scrolling wrapper, so that a phone scrolls them and not the page.
 */
import { readFileSync } from "node:fs";
import { marked } from "marked";
import type { Plugin } from "vite";

const MARKER = "<!-- language reference -->";

function renderReference(markdown: string): string {
  const html = marked.parse(markdown.replace(/^# .*\n/, ""), { async: false, gfm: true });
  return html.replace(/<table>/g, '<div class="table-scroll"><table>').replace(/<\/table>/g, "</table></div>").replace(/<h2>/g, "<h3>").replace(/<\/h2>/g, "</h3>");
}

export function languageReference(path: string): Plugin {
  return {
    name: "language-reference",
    transformIndexHtml(html) {
      return html.includes(MARKER) ? html.replace(MARKER, renderReference(readFileSync(path, "utf8"))) : html;
    },
  };
}
