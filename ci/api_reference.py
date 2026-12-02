"""The API reference the site serves under api/: Haddock's pages of the glados library, made
to work under the site's Content Security Policy, which loads nothing from elsewhere.

- Only what the pages use is copied: the module pages, the index, the hyperlinked source,
  Haddock's script, stylesheets and image, and doc-index.json, which the quick jump reads.
- Haddock's MathJax (the documentation has no formula) and its Google Fonts stylesheet are
  left out: the pages fall back to the next fonts Haddock's stylesheet names.
- Links to the other packages (base, containers, bytestring) point to their pages on Hackage:
  the site only holds the documentation of glados.

Every page is then checked: scripts, stylesheets and images are copied files, no inline
script, style or event handler is left, and every link stays in the directory, except those
to Hackage and to Haddock's home page.

Usage: python3 ci/api_reference.py HADDOCK_DIRECTORY OUTPUT_DIRECTORY
"""

from __future__ import annotations

import re
import shutil
import sys
from pathlib import Path
from urllib.parse import unquote, urlsplit

ASSETS = (
    "haddock-bundle.min.js",
    "linuwial.css",
    "quick-jump.css",
    "synopsis.png",
    "doc-index.json",
    "src/style.css",
    "src/highlight.js",
)
HACKAGE = "https://hackage.haskell.org/package/"
# Where a link may leave the reference: the other packages, and Haddock's credit in the footer.
OUTSIDE_LINKS = (HACKAGE, "http://www.haskell.org/haddock/")

MATHJAX = re.compile(r'<script type="text/x-mathjax-config">.*?</script>|<script src="https://[^"]*/MathJax\.js[^"]*"[^>]*></script>', re.DOTALL)
GOOGLE_FONTS = re.compile(r'<link\b[^>]*href="https://fonts\.googleapis\.com/[^"]*"[^>]*>')
# ../base-4.20.2.0/Data-Maybe.html#t:Maybe: a page of another package, next to this one.
OTHER_PACKAGE = re.compile(r'href="(?:\.\./)+([A-Za-z][A-Za-z0-9-]*-[0-9]+(?:\.[0-9]+)*)/([^"]*)"')

TAG = re.compile(r"<(a|link|script|img)\b([^>]*)>", re.IGNORECASE)
ATTRIBUTE = re.compile(r'\b(href|src)="([^"]*)"')
SCRIPT = re.compile(r"<script\b([^>]*)>(.*?)</script>", re.DOTALL | re.IGNORECASE)
INLINE = re.compile(r"<style\b|\sstyle=\"|\son[a-z]+=\"", re.IGNORECASE)
CSS_URL = re.compile(r"url\(\s*[\"']?([^\"')]+)")


def rewrite_page(html: str, package: str) -> str:
    """The page without what it would load from elsewhere, linking other packages on Hackage."""

    def to_hackage(match: re.Match[str]) -> str:
        if match.group(1) == package:
            raise ValueError(f"a link to {package} itself as another package: {match.group(0)}")
        return f'href="{HACKAGE}{match.group(1)}/docs/{match.group(2)}"'

    return OTHER_PACKAGE.sub(to_hackage, GOOGLE_FONTS.sub("", MATHJAX.sub("", html)))


def local_target(root: Path, page: Path, reference: str) -> str | None:
    """Why a reference from a page does not name a file of the reference, or None if it does."""
    parts = urlsplit(reference)
    if parts.scheme or parts.netloc:
        return "loads from elsewhere"
    if parts.path == "":
        return None
    target = (page.parent / unquote(parts.path)).resolve()
    if not target.is_relative_to(root.resolve()):
        return "leaves the directory"
    return None if target.is_file() else "names no file"


def page_problems(root: Path, page: Path) -> list[str]:
    html = page.read_text(encoding="utf-8")
    name = page.relative_to(root).as_posix()
    problems = [f"{name}: inline script" for attributes, body in SCRIPT.findall(html) if "src=" not in attributes and body.strip()]
    if INLINE.search(html):
        problems.append(f"{name}: inline style or event handler")
    for tag, attributes in TAG.findall(html):
        for _, reference in ATTRIBUTE.findall(attributes):
            if tag.lower() == "a" and reference.startswith(OUTSIDE_LINKS):
                continue
            why = local_target(root, page, reference)
            if why is not None:
                problems.append(f"{name}: <{tag}> {reference} {why}")
    return problems


def stylesheet_problems(root: Path, stylesheet: Path) -> list[str]:
    name = stylesheet.relative_to(root).as_posix()
    found = (local_target(root, stylesheet, url) for url in CSS_URL.findall(stylesheet.read_text(encoding="utf-8")))
    return [f"{name}: url() {why}" for why in found if why is not None]


def problems(root: Path) -> list[str]:
    """What would break under the site's policy, or point nowhere: empty when all is well."""
    pages = sorted(root.rglob("*.html"))
    stylesheets = sorted(root.rglob("*.css"))
    return [p for page in pages for p in page_problems(root, page)] + [p for css in stylesheets for p in stylesheet_problems(root, css)]


def build(source: Path, output: Path) -> list[str]:
    """Writes the reference from Haddock's directory, and returns its problems."""
    if output.exists():
        shutil.rmtree(output)
    (output / "src").mkdir(parents=True)
    for asset in ASSETS:
        shutil.copyfile(source / asset, output / asset)
    for page in [*source.glob("*.html"), *(source / "src").glob("*.html")]:
        target = output / page.relative_to(source)
        target.write_text(rewrite_page(page.read_text(encoding="utf-8"), source.name), encoding="utf-8")
    return problems(output)


def main(source: str, output: str) -> int:
    found = build(Path(source), Path(output))
    for problem in found:
        print(f"api reference: {problem}", file=sys.stderr)
    if found:
        return 1
    files = [f for f in Path(output).rglob("*") if f.is_file()]
    pages = sum(1 for f in files if f.suffix == ".html")
    print(f"API reference in {output}: {pages} pages, {len(files)} files, {sum(f.stat().st_size for f in files)} bytes")
    return 0


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit("usage: python3 ci/api_reference.py HADDOCK_DIRECTORY OUTPUT_DIRECTORY")
    sys.exit(main(sys.argv[1], sys.argv[2]))
