# Third-party software

The web demo ships code written by others. This list is generated from the bundle and
`web/package-lock.json` by `web/scripts/third-party.ts`: the build fails when a component,
a licence or an upstream changes, and `npm run third-party` in `web/` rewrites it. The exact
versions of the npm packages are in `web/package-lock.json` and, with the licence texts, on
the site's "Third-party software" page (`web/third-party.html`).

## Components not from npm

| Component | Version | Licence | Upstream | On the page |
| --- | --- | --- | --- | --- |
| GHC runtime system and libraries | 9.10.3 | BSD-3-Clause | https://www.haskell.org/ghc/ | The Haskell runtime and the libraries compiled into glados.wasm by GHC 9.10.3: rts, base, ghc-internal, ghc-prim, ghc-bignum, containers, bytestring, filepath |
| GMP | 6.3.0 | LGPL-3.0-or-later | https://gmplib.org | The library of GHC's big integers, compiled into glados.wasm. Its source: https://gmplib.org/download/gmp/gmp-6.3.0.tar.xz (SHA-256 a3c2b80201b89e68616f4ad30bc66aee4927c3ce50e33929ca819d5c43538898) |
| wasi-libc | WASI SDK 29 | Apache-2.0 WITH LLVM-exception OR Apache-2.0 OR MIT | https://github.com/WebAssembly/wasi-libc | The C library compiled into glados.wasm by the WASI SDK 29, with parts of musl (MIT) and dlmalloc (CC0) |
| compiler-rt builtins | WASI SDK 29 | Apache-2.0 WITH LLVM-exception | https://github.com/llvm/llvm-project | LLVM's low-level arithmetic routines, compiled into glados.wasm by the WASI SDK 29 |
| Haddock | 2.31.1 | BSD-2-Clause | https://gitlab.haskell.org/ghc/haddock | The script, stylesheets and image of the API reference (api/), as Haddock 2.31.1 of GHC 9.10.3 writes them: haddock-bundle.min.js, linuwial.css, quick-jump.css, synopsis.png, and the source view's style.css and highlight.js |
| Preact | 8.3.1 | MIT | https://github.com/preactjs/preact | Bundled by Haddock into haddock-bundle.min.js: the quick jump of the API reference |
| Fuse.js | 3.3.0 | Apache-2.0 | https://github.com/krisk/Fuse | Bundled by Haddock into haddock-bundle.min.js: the fuzzy search of the quick jump |
| browser-pack | 6.1.0 | MIT | https://github.com/browserify/browser-pack | Bundled by Haddock into haddock-bundle.min.js: the module loader browserify wraps the script in |

## npm packages bundled into the page

| Component | Licence | Upstream | On the page |
| --- | --- | --- | --- |
| @bjorn3/browser_wasi_shim | MIT OR Apache-2.0 | https://github.com/bjorn3/browser_wasi_shim | Code bundled into the page's JavaScript |
| @fontsource-variable/inter | OFL-1.1 | https://github.com/fontsource/font-files | Font files and their CSS |
| @fontsource/jetbrains-mono | OFL-1.1 | https://github.com/fontsource/font-files | Font files and their CSS |
| vite | MIT | https://github.com/vitejs/vite | Code bundled into the page's JavaScript |
