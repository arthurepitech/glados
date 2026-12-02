/**
 * The language reference of the page: docs/language.md, the document of the repository,
 * turned into HTML at build time (marked runs in the build only; the page ships no Markdown
 * code), with a table of contents of its sections. Tables get a scrolling wrapper, so that a
 * phone scrolls them and not the page.
 */
import { readFileSync } from "node:fs";
import { marked } from "marked";
import type { Plugin } from "vite";

const MARKER = "<!-- language reference -->";
const CONTENTS = "<!-- language reference contents -->";

/** An id for a heading: its words, lowercase, joined by dashes, under the reference's prefix. */
export function slug(text: string): string {
  const words = text
    .replace(/<[^>]*>/g, "")
    .replace(/&[a-z]+;|&#\d+;/g, " ")
    .toLowerCase()
    .match(/[a-z0-9]+/g);
  return `reference-${(words ?? ["section"]).join("-")}`;
}

/** The sections of the reference, each heading given an id, and the list of links to them. */
export function withContents(html: string): { html: string; contents: string } {
  const links: string[] = [];
  const withIds = html.replace(/<h3>(.*?)<\/h3>/g, (_, inner: string) => {
    const id = slug(inner);
    links.push(`<li><a href="#${id}">${inner.replace(/<[^>]*>/g, "")}</a></li>`);
    return `<h3 id="${id}">${inner}</h3>`;
  });
  return { html: withIds, contents: links.join("\n") };
}

function renderReference(markdown: string): string {
  const html = marked.parse(markdown.replace(/^# .*\n/, ""), { async: false, gfm: true });
  // Blocks that may scroll sideways take the focus, so that the keyboard can scroll them too.
  return html
    .replace(/<table>/g, '<div class="table-scroll" tabindex="0" role="region" aria-label="Table, scrolls sideways on a narrow screen"><table>')
    .replace(/<\/table>/g, "</table></div>")
    .replace(/<pre>/g, '<pre tabindex="0">')
    .replace(/<h2>/g, "<h3>")
    .replace(/<\/h2>/g, "</h3>");
}

export function languageReference(path: string): Plugin {
  return {
    name: "language-reference",
    transformIndexHtml(html) {
      if (!html.includes(MARKER)) return html;
      const { html: reference, contents } = withContents(renderReference(readFileSync(path, "utf8")));
      return html.replace(MARKER, reference).replace(CONTENTS, contents);
    },
  };
}
