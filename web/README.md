# The web page

The page runs the real `glados`: the Haskell of the repository compiled to WebAssembly by
GHC's wasm backend, a WASI command run in the browser by
[browser_wasi_shim](https://github.com/bjorn3/browser_wasi_shim).

```bash
make wasm        # web/src/wasm/glados.wasm, built in Docker (wasm/Dockerfile)
make api         # web/public/api, the API reference: Haddock in the CI image (make docs)
npm install
npm run dev      # the page, at http://localhost:5173
make test        # typecheck, Vitest, the build, Playwright
```

| Path | Content |
| --- | --- |
| `wasm/` | The toolchain image (ghc-wasm-meta pinned by commit, every download checked against its hash by `verified-curl`), the cabal project of the WebAssembly build and its script |
| `src/core/wasi.ts` | Runs `glados.wasm`: arguments, standard input, a directory with the program, the two outputs; stops a run past a megabyte of output |
| `src/core/runtime.ts`, `src/core/worker.ts` | One worker per run, ended after twenty seconds, so a program that never ends cannot freeze the page |
| `src/core/golden.ts`, `src/core/examples.ts` | Part 1's comparison suite and Chez's recordings, and the examples of part 2, read from the repository at build time |
| `src/core/explain.ts` | Reads what `glados --explain` prints: tokens, tree, bytecode, the steps of the machine |
| `src/subject/recording.ts` | Reads `rules.json` from CI and decides what the page may claim |
| `src/subject/measures.ts` | Reads `tests.json` from CI: the counts of the suites and the coverage, shown only for the commit the page is built from |
| `public/api/` | The API reference, served under `api/`: Haddock's pages of the library, made by `ci/api_reference.py` to load nothing from elsewhere; the build stops without it (`scripts/api-reference.ts`) |
| `src/ui/` | The rules card, the two playgrounds, the stages and the step-by-step view of the machine |
| `scripts/reference.ts` | Renders `docs/language.md` into the page at build time |
| `scripts/third-party.ts`, `third-party/` | The third-party page and `THIRD-PARTY.md`, generated from what the bundle and `public/` ship |
| `scripts/sbom.ts` | The CycloneDX SBOM of what the site ships, attested by the release |

The page needs `script-src 'self' 'wasm-unsafe-eval'` (WebAssembly) and workers from its own
origin; the Playwright tests run it, and the API reference, under the production Content
Security Policy.
