/**
 * The API reference the page links to: Haddock's pages of the library, written to public/api
 * by make api (make docs at the root, then ci/api_reference.py), and copied as they are by the
 * build. The build stops without it, so that a site never ships links that lead nowhere.
 */
import { existsSync } from "node:fs";
import { join } from "node:path";
import type { Plugin } from "vite";

export function apiReference(directory: string): Plugin {
  return {
    name: "api-reference",
    apply: "build",
    buildStart() {
      if (!existsSync(join(directory, "index.html"))) this.error(`no API reference in ${directory}: run make api in web/ (Haddock, in the CI image)`);
    },
  };
}
