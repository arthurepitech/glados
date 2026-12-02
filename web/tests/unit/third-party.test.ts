import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { escapeHtml, licenceText, packageOf, publicFiles, renderHtml, renderMarkdown, sbomEntries, staleEntries, withStylesheetsOf, type Component } from "../../scripts/third-party";

const modules = fileURLToPath(new URL("../../node_modules/", import.meta.url));

const component = (changes: Partial<Component> = {}): Component => ({
  source: "declared",
  name: "musl libc",
  part: "The C library",
  version: "1.2.6",
  licence: "MIT",
  url: "https://musl.libc.org",
  text: "Copyright © 2005-2020 Rich Felker, et al.",
  ...changes,
});

describe("packageOf", () => {
  it("names the npm package of a module or an asset", () => {
    expect(packageOf("/repo/web/node_modules/@fontsource/jetbrains-mono/latin-400.css")).toBe("@fontsource/jetbrains-mono");
    expect(packageOf("node_modules/@fontsource-variable/inter/files/inter-latin-wght-normal.woff2")).toBe("@fontsource-variable/inter");
    expect(packageOf("/repo/node_modules/a/node_modules/b/index.js")).toBe("b");
  });

  it("knows the helpers the bundler writes into the page", () => {
    expect(packageOf("\0vite/preload-helper.js")).toBe("vite");
    expect(packageOf("__vite-browser-external")).toBe("vite");
    expect(packageOf("\0rolldown/runtime.js")).toBe("rolldown");
  });

  it("leaves the project's own files out", () => {
    expect(packageOf("/repo/web/src/main.ts")).toBeNull();
    expect(packageOf("/repo/subject/allowed-functions.txt?raw")).toBeNull();
    expect(packageOf("src/wasm/glados.wasm")).toBeNull();
  });
});

describe("publicFiles", () => {
  it("names every file the build copies from public/, the API reference's included", () => {
    const root = mkdtempSync(join(tmpdir(), "third-party-"));
    try {
      mkdirSync(join(root, "public", "api", "src"), { recursive: true });
      for (const file of ["favicon.svg", "api/haddock-bundle.min.js", "api/src/style.css"]) writeFileSync(join(root, "public", file), "");
      expect(publicFiles(root)).toEqual(expect.arrayContaining(["public/favicon.svg", "public/api/haddock-bundle.min.js", "public/api/src/style.css"]));
    } finally {
      rmSync(root, { recursive: true });
    }
  });

  it("names none when there is no public/", () => {
    expect(publicFiles(fileURLToPath(new URL("../../src/", import.meta.url)))).toEqual([]);
  });
});

describe("licenceText", () => {
  it("reads the licence of a package", () => {
    expect(licenceText(`${modules}@fontsource/jetbrains-mono`)).toContain("SIL OPEN FONT LICENSE");
  });

  it("keeps only the package's own licence when it appends those it bundles for itself", () => {
    const vite = licenceText(`${modules}vite`);
    expect(vite).toContain("Permission is hereby granted");
    expect(vite).not.toContain("Licenses of bundled dependencies");
  });

  it("says which package has no licence file", () => {
    expect(() => licenceText(fileURLToPath(new URL(".", import.meta.url)))).toThrow(/no licence file/);
  });
});

describe("rendering", () => {
  it("escapes every text that reaches the page", () => {
    expect(escapeHtml(`<a href="x">&</a>`)).toBe("&lt;a href=&quot;x&quot;&gt;&amp;&lt;/a&gt;");
    const html = renderHtml([component({ text: "<script>alert(1)</script>" })]);
    expect(html).not.toContain("<script>");
    expect(html).toContain("&lt;script&gt;");
  });

  it("links an https upstream only, and explains a missing text", () => {
    const html = renderHtml([component(), component({ name: "dlmalloc", url: "javascript:alert(1)", text: null, note: "Public domain." })]);
    expect(html).toContain('<a href="https://musl.libc.org">');
    expect(html).not.toContain('href="javascript:');
    expect(html).toContain("<p>Public domain.</p>");
    expect(html).toContain('id="musl-libc"');
  });

  it("writes one row of THIRD-PARTY.md per component, without the npm versions", () => {
    const markdown = renderMarkdown([component(), npm()]);
    expect(markdown).toContain("| musl libc | 1.2.6 | MIT | https://musl.libc.org | The C library |");
    expect(markdown).toContain("| vite | MIT | https://github.com/vitejs/vite | Code bundled into the page's JavaScript |");
    expect(markdown).not.toContain("8.4.0");
  });
});

const npm = (changes: Partial<Component> = {}): Component =>
  component({ source: "npm", name: "vite", version: "8.4.0", url: "https://github.com/vitejs/vite", part: "Code bundled into the page's JavaScript", ...changes });

describe("staleEntries", () => {
  const committed = renderMarkdown([component(), npm()]);

  it("lets an npm version bump through", () => {
    expect(staleEntries(committed, [component(), npm({ version: "8.5.0" })])).toEqual([]);
  });

  it("stops a new package, a licence change and a package no longer shipped", () => {
    expect(staleEntries(committed, [component(), npm(), npm({ name: "left-pad", url: "https://github.com/left-pad/left-pad" })])).toEqual([
      "missing | left-pad | MIT | https://github.com/left-pad/left-pad | Code bundled into the page's JavaScript |",
    ]);
    expect(staleEntries(committed, [component(), npm({ licence: "ISC" })])).toEqual([
      "missing | vite | ISC | https://github.com/vitejs/vite | Code bundled into the page's JavaScript |",
      "no longer shipped | vite | MIT | https://github.com/vitejs/vite | Code bundled into the page's JavaScript |",
    ]);
    expect(staleEntries(committed, [component()])).toHaveLength(1);
  });

  it("keeps checking the versions kept by hand", () => {
    expect(staleEntries(committed, [component({ version: "1.2.7" }), npm()])).toHaveLength(2);
  });

  it("stops a file whose table is right but whose text changed", () => {
    expect(staleEntries(committed.replace("Third-party software", "Software"), [component(), npm()])).toEqual(["the text around the tables"]);
  });
});

describe("withStylesheetsOf", () => {
  const home = `<head>
    <link rel="stylesheet" crossorigin href="./assets/index-a.css">
    <link rel="stylesheet" crossorigin href="./assets/main-b.css">
  </head>`;

  it("gives the page the home page's stylesheets, in their order, where its own was", () => {
    const page = `<head>
    <link rel="icon" href="./favicon.svg" />
    <link rel="stylesheet" crossorigin href="./assets/main-b.css">
  </head>`;
    expect(withStylesheetsOf(home, page)).toBe(`<head>
    <link rel="icon" href="./favicon.svg" />
    <link rel="stylesheet" crossorigin href="./assets/index-a.css">
    <link rel="stylesheet" crossorigin href="./assets/main-b.css">
  </head>`);
  });

  it("adds them before the end of the head when the page links none", () => {
    expect(withStylesheetsOf(home, "<head>\n  </head>")).toContain('href="./assets/index-a.css">\n    <link rel="stylesheet" crossorigin href="./assets/main-b.css">\n  </head>');
  });

  it("never adds a script", () => {
    expect(withStylesheetsOf(home, "<head></head>")).not.toContain("<script");
  });
});

describe("sbomEntries", () => {
  it("drops the licence texts and gives every component a package URL", () => {
    const entries = sbomEntries([component({ purl: "pkg:generic/musl@1.2.6" }), npm({ name: "@fontsource/jetbrains-mono", version: "5.3.0" })]);
    expect(entries.map((entry) => entry.purl)).toEqual(["pkg:generic/musl@1.2.6", "pkg:npm/%40fontsource/jetbrains-mono@5.3.0"]);
    expect(entries.every((entry) => !("text" in entry))).toBe(true);
  });
});
