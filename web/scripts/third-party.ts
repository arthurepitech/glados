/**
 * The "Third-party software" page and THIRD-PARTY.md, generated from what the build really
 * ships: npm packages are read from the bundles (the page's and its workers'), with their
 * version and licence from package-lock.json and their licence text from node_modules; the
 * components npm does not know about (third-party/components.json) are listed when the
 * bundle or public/ ships their files: glados.wasm, and the API reference under public/api.
 * THIRD-PARTY.md lists them without npm versions, which live in package-lock.json and on the
 * page: the build fails only when a component, a licence or an upstream changes, or a
 * hand-kept version, never on an npm version bump. THIRD_PARTY_WRITE=1 rewrites it.
 * The page has no script, so it links the home page's own stylesheets, fonts included.
 * third-party.json, the same list without the texts, feeds the SBOM of the release.
 */
import { existsSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import { basename, join, sep } from "node:path";
import type { IndexHtmlTransformContext, Plugin } from "vite";

type Bundle = NonNullable<IndexHtmlTransformContext["bundle"]>;

export interface Component {
  /** npm: read from the bundle and the lockfile; declared: kept by hand in components.json. */
  source: "npm" | "declared";
  name: string;
  part: string;
  version: string;
  licence: string;
  url: string;
  /** The licence text the licence requires to ship, or null with a note saying why none is. */
  text: string | null;
  note?: string;
  /** The package URL of the SBOM: given in components.json, derived for npm. */
  purl?: string;
}

interface DeclaredComponent extends Omit<Component, "text" | "source"> {
  text: string | null;
  shippedWith: string;
  pinnedIn?: { file: string; pattern: string };
}

const MARKER = "<!-- third-party -->";
const HOME = "index.html";
const PAGE = "third-party.html";
const STYLESHEET = /<link rel="stylesheet"[^>]*>/g;
// LICENSE, COPYING, OFL.txt, and for a package under two licences, LICENSE-MIT and the like.
const LICENCE_FILE = /^(licen[cs]e|copying|ofl)([-.][a-z0-9]+)?(\.(md|txt))?$/i;
// Some packages append the licences of what they bundle for themselves, which the page does not ship.
const BUNDLED_SECTION = /^#+\s*Licenses of bundled dependencies/im;
const VIRTUAL: [RegExp, string][] = [
  [/^vite\//, "vite"],
  [/^__vite-browser-external/, "vite"],
  [/^rolldown\//, "rolldown"],
];

/** The npm package a module or asset of the bundle comes from, or null for the project's own. */
export function packageOf(id: string): string | null {
  const path = id.replace(/^\0/, "").split("?")[0] ?? "";
  const start = path.lastIndexOf("node_modules/");
  if (start >= 0) {
    const [scope, name] = path.slice(start + "node_modules/".length).split("/");
    return scope?.startsWith("@") ? `${scope}/${name}` : (scope ?? null);
  }
  return VIRTUAL.find(([pattern]) => pattern.test(path))?.[1] ?? null;
}

/** Every module and asset name of the bundle. */
function bundledIds(bundle: Bundle): string[] {
  return Object.values(bundle).flatMap((item) => (item.type === "chunk" ? item.moduleIds : item.originalFileNames));
}

/** The files of public/, which the build copies as they are, named as public/api/linuwial.css. */
export function publicFiles(root: string): string[] {
  const directory = join(root, "public");
  if (!existsSync(directory)) return [];
  return readdirSync(directory, { encoding: "utf8", recursive: true }).map((path) => `public/${path.split(sep).join("/")}`);
}

/** The licence text of a package; for one under several licences, every text, one after the other. */
export function licenceText(directory: string): string {
  const files = readdirSync(directory)
    .filter((name) => LICENCE_FILE.test(name))
    .sort();
  if (files.length === 0) throw new Error(`third-party: no licence file in ${directory}`);
  const text = files.map((file) => readFileSync(join(directory, file), "utf8").trim()).join("\n\n");
  const cut = text.search(BUNDLED_SECTION);
  return (cut < 0 ? text : text.slice(0, cut)).trim();
}

function repositoryUrl(manifest: { repository?: string | { url?: string }; homepage?: string }): string {
  const repository = typeof manifest.repository === "string" ? manifest.repository : manifest.repository?.url;
  return (repository ?? manifest.homepage ?? "").replace(/^git\+/, "").replace(/\.git$/, "");
}

function npmComponents(root: string, ids: string[]): Component[] {
  const lock = JSON.parse(readFileSync(join(root, "package-lock.json"), "utf8")) as { packages: Record<string, { version?: string; license?: string }> };
  const names = [...new Set(ids.map(packageOf).filter((name): name is string => name !== null))].sort();
  return names.map((name) => {
    const locked = lock.packages[`node_modules/${name}`];
    if (locked?.version === undefined || locked.license === undefined) throw new Error(`third-party: ${name} is not in package-lock.json`);
    const directory = join(root, "node_modules", name);
    const fonts = ids.some((id) => packageOf(id) === name && /\.(woff2?|ttf)$/.test(id));
    return {
      source: "npm" as const,
      name,
      part: fonts ? "Font files and their CSS" : "Code bundled into the page's JavaScript",
      version: locked.version,
      licence: locked.license,
      url: repositoryUrl(JSON.parse(readFileSync(join(directory, "package.json"), "utf8"))),
      text: licenceText(directory),
    };
  });
}

function declaredComponents(root: string, ids: string[]): Component[] {
  const declared = JSON.parse(readFileSync(join(root, "third-party", "components.json"), "utf8")) as DeclaredComponent[];
  return declared
    .filter((component) => ids.some((id) => id.includes(component.shippedWith)))
    .map(({ shippedWith: _shippedWith, pinnedIn, text, ...component }) => {
      // The pattern comes from components.json in the repository and runs at build time only.
      // nosemgrep: javascript.lang.security.audit.detect-non-literal-regexp.detect-non-literal-regexp
      const pinned = pinnedIn === undefined ? undefined : new RegExp(pinnedIn.pattern).exec(readFileSync(join(root, pinnedIn.file), "utf8"))?.[1];
      if (pinnedIn !== undefined && pinned !== component.version)
        throw new Error(`third-party: ${component.name} is ${component.version} in components.json but ${pinned ?? "absent"} in ${pinnedIn.file}`);
      return { ...component, source: "declared" as const, text: text === null ? null : readFileSync(join(root, "third-party", text), "utf8").trim() };
    });
}

/** The list without the licence texts, each with its package URL, for the SBOM. */
export function sbomEntries(components: Component[]): Omit<Component, "text">[] {
  return components.map(({ text: _text, ...component }) => ({
    ...component,
    purl: component.purl ?? `pkg:npm/${component.name.replace("@", "%40")}@${component.version}`,
  }));
}

export function escapeHtml(text: string): string {
  return text.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;");
}

/** THIRD-PARTY.md: the hand-kept components with their versions, the npm ones without. */
export function renderMarkdown(components: Component[]): string {
  const declared = components.filter((c) => c.source === "declared").map((c) => `| ${c.name} | ${c.version} | ${c.licence} | ${c.url} | ${c.part} |`);
  const npm = components.filter((c) => c.source === "npm").map((c) => `| ${c.name} | ${c.licence} | ${c.url} | ${c.part} |`);
  return `# Third-party software

The web demo ships code written by others. This list is generated from the bundle and
\`web/package-lock.json\` by \`web/scripts/third-party.ts\`: the build fails when a component,
a licence or an upstream changes, and \`npm run third-party\` in \`web/\` rewrites it. The exact
versions of the npm packages are in \`web/package-lock.json\` and, with the licence texts, on
the site's "Third-party software" page (\`web/third-party.html\`).

## Components not from npm

| Component | Version | Licence | Upstream | On the page |
| --- | --- | --- | --- | --- |
${declared.join("\n")}

## npm packages bundled into the page

| Component | Licence | Upstream | On the page |
| --- | --- | --- | --- |
${npm.join("\n")}
`;
}

/** What THIRD-PARTY.md lacks or lists in excess, row by row: empty when it is up to date. */
export function staleEntries(committed: string, components: Component[]): string[] {
  const expected = renderMarkdown(components);
  if (committed === expected) return [];
  const rows = (text: string) => new Set(text.split("\n").filter((line) => /^\| (?!Component |---)/.test(line)));
  const want = rows(expected);
  const have = rows(committed);
  const differences = [...[...want].filter((row) => !have.has(row)).map((row) => `missing ${row}`), ...[...have].filter((row) => !want.has(row)).map((row) => `no longer shipped ${row}`)];
  return differences.length > 0 ? differences : ["the text around the tables"];
}

export function renderHtml(components: Component[]): string {
  const slug = (name: string) => name.toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "");
  const items = components.map(
    (c) => `<li><a href="#${slug(c.name)}">${escapeHtml(c.name)}</a> <span class="tag">${escapeHtml(c.version)}</span> <span class="tag">${escapeHtml(c.licence)}</span><span>${escapeHtml(c.part)}</span></li>`,
  );
  const sections = components.map(
    (c) => `<section class="legal__licence" id="${slug(c.name)}" aria-labelledby="${slug(c.name)}-title">
<h2 id="${slug(c.name)}-title">${escapeHtml(c.name)} ${escapeHtml(c.version)}</h2>
<p>${escapeHtml(c.licence)}, from ${/^https:\/\//.test(c.url) ? `<a href="${escapeHtml(c.url)}">${escapeHtml(c.url)}</a>` : escapeHtml(c.url)}.</p>
${c.text === null ? `<p>${escapeHtml(c.note ?? "")}</p>` : `<pre>${escapeHtml(c.text)}</pre>`}
</section>`,
  );
  return `<ul class="legal__list">\n${items.join("\n")}\n</ul>\n${sections.join("\n")}`;
}

/**
 * The page with exactly the stylesheet links of the home page, as the build named them: the
 * home page gets its fonts from a script import, which a page without script never loads.
 */
export function withStylesheetsOf(home: string, page: string): string {
  const links = (home.match(STYLESHEET) ?? []).join("\n    ");
  const stripped = page.replace(STYLESHEET, "\0");
  const first = stripped.indexOf("\0");
  const placed = first < 0 ? stripped.replace("</head>", `  ${links}\n  </head>`) : `${stripped.slice(0, first)}${links}${stripped.slice(first + 1)}`;
  return placed.replace(/\n\s*\0/g, "");
}

/** Fills the page's marker with the list and the licence texts, and keeps THIRD-PARTY.md in step. */
/** The modules of the worker bundles, which Vite builds apart from the page's bundle. */
const workerModules = new Set<string>();

/** Collects the modules of a worker bundle: give it to Vite's worker.plugins. */
export function thirdPartyWorker(): Plugin {
  return {
    name: "third-party-worker",
    generateBundle(_options, bundle) {
      for (const id of bundledIds(bundle)) workerModules.add(id);
    },
  };
}

export function thirdParty(root: string, markdownPath: string): Plugin {
  let shipped: Component[] = [];
  return {
    name: "third-party",
    transformIndexHtml: {
      order: "post",
      handler(html, context) {
        if (!html.includes(MARKER)) return html;
        if (context.bundle === undefined) return html.replace(MARKER, "<p>The list is generated by the production build.</p>");
        const ids = [...bundledIds(context.bundle), ...workerModules, ...publicFiles(root)];
        const components = [...declaredComponents(root, ids), ...npmComponents(root, ids)];
        shipped = components;
        if (process.env.THIRD_PARTY_WRITE === "1") writeFileSync(markdownPath, renderMarkdown(components));
        else {
          const stale = staleEntries(existsSync(markdownPath) ? readFileSync(markdownPath, "utf8") : "", components);
          if (stale.length > 0)
            throw new Error(`third-party: ${basename(markdownPath)} is out of date (${stale.join("; ")}): run npm run third-party in web/`);
        }
        return html.replace(MARKER, renderHtml(components));
      },
    },
    // After Vite has written both pages (its own hook has no order), so the home page's links exist.
    generateBundle: {
      order: "post",
      handler(_options, bundle) {
        const home = bundle[HOME];
        const page = bundle[PAGE];
        if (home?.type === "asset" && page?.type === "asset") page.source = withStylesheetsOf(String(home.source), String(page.source));
        if (shipped.length > 0) this.emitFile({ type: "asset", fileName: "third-party.json", source: `${JSON.stringify(sbomEntries(shipped), null, 2)}\n` });
      },
    },
  };
}
