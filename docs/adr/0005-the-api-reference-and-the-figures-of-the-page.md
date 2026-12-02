# 5. The API reference and the figures of the page

Status: accepted

## Context

The library is documented with Haddock, and the page quotes the tests: how many each suite
runs and how much of the code they cover. Both change with every commit. Publishing the
reference elsewhere would need a token with write access to another repository, and figures
typed into the page drift from what the tests really do.

## Decision

- The reference ships inside the signed site image, under `api/`. CI runs `make docs`:
  Haddock on the library, then `ci/api_reference.py`, which keeps only what the pages use,
  leaves out Haddock's MathJax and Google Fonts, links the other packages on Hackage, and fails
  when a page would load anything from elsewhere or link to nothing. Playwright opens it under
  the server's Content Security Policy. No workflow needs a secret: the jobs use only the
  token GitHub gives each run.
- Haddock's script and stylesheets, and the packages its script bundles, are listed on the
  third-party page with their licences, as the other components the site ships.
- `ci/coverage.py` writes `tests.json` in the run that measures the coverage: the number of
  examples of each suite and the covered lines and branches. The page shows these figures only
  when the record is of the commit it is built from, and placeholders otherwise.

## Consequences

The site's build needs the reference (`make api` in `web/`, which runs Haddock in the CI
image), as it needs `glados.wasm`. The page's figures are always those of its own commit.
