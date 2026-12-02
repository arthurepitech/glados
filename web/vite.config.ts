import { fileURLToPath } from "node:url";
import { defineConfig } from "vitest/config";
import { apiReference } from "./scripts/api-reference.ts";
import { languageReference } from "./scripts/reference.ts";
import { thirdParty, thirdPartyWorker } from "./scripts/third-party.ts";

const root = fileURLToPath(new URL(".", import.meta.url));
const repository = (path: string) => fileURLToPath(new URL(`../${path}`, import.meta.url));

export default defineConfig({
  base: "./",
  // The comparison suite, the examples and the reference are read from the repository.
  server: { fs: { allow: [".", "../tests/golden", "../examples", "../docs"] } },
  worker: { format: "es", plugins: () => [thirdPartyWorker()] },
  build: {
    target: "es2022",
    assetsInlineLimit: 0,
    rolldownOptions: { input: { index: "index.html", "third-party": "third-party.html" } },
  },
  plugins: [languageReference(repository("docs/language.md")), apiReference(`${root}public/api`), thirdParty(root, repository("THIRD-PARTY.md"))],
  test: {
    include: ["tests/unit/**/*.test.ts", "tests/integration/**/*.test.ts"],
    environment: "node",
  },
});
