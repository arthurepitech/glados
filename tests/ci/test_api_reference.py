"""ci/api_reference.py: the reference keeps to the site's policy and links within itself or to Hackage."""

import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path

SPEC = importlib.util.spec_from_file_location("api_reference", Path(__file__).resolve().parents[2] / "ci" / "api_reference.py")
assert SPEC is not None and SPEC.loader is not None
api_reference = importlib.util.module_from_spec(SPEC)
sys.modules["api_reference"] = api_reference
SPEC.loader.exec_module(api_reference)

HEAD = (
    '<link href="linuwial.css" rel="stylesheet" type="text/css" title="Linuwial" />'
    '<link rel="stylesheet" type="text/css" href="https://fonts.googleapis.com/css?family=PT+Sans:400,400i,700" />'
    '<script src="haddock-bundle.min.js" async="async" type="text/javascript"></script>'
    '<script type="text/x-mathjax-config">MathJax.Hub.Config({ tex2jax: { processClass: "mathjax", ignoreClass: ".*" } });</script>'
    '<script src="https://cdnjs.cloudflare.com/ajax/libs/mathjax/2.7.5/MathJax.js?config=TeX-AMS-MML_HTMLorMML" type="text/javascript"></script>'
)
MODULE = (
    f"<html><head>{HEAD}</head><body>"
    '<a href="../base-4.20.2.0/Prelude.html#t:String">String</a> '
    '<a href="../containers-0.7/Data-Map-Internal.html#t:Map">Map</a> '
    '<a href="Glados-Cli.html#v:main">main</a> <a href="src/Glados.Cli.html#line-3">Source</a> '
    '<a href="#t:Mode">Mode</a> <a href="http://www.haskell.org/haddock/">Haddock</a>'
    "</body></html>"
)
SOURCE = (
    '<html><head><link rel="stylesheet" type="text/css" href="style.css" /><script type="text/javascript" src="highlight.js"></script></head>'
    '<body><a href="../Glados-Cli.html">doc</a> <a href="../base-4.20.2.0/Data-String.html#t:IsString">IsString</a></body></html>'
)


def haddock_directory(root: Path) -> Path:
    """A small Haddock output, with every file the reference copies and some it leaves out."""
    source = root / "glados-1.0.0"
    (source / "src").mkdir(parents=True)
    for asset in api_reference.ASSETS:
        (source / asset).write_text("url(synopsis.png)" if asset == "linuwial.css" else "", encoding="utf-8")
    for leftover in ["glados.haddock", "glados.txt", "meta.json", "README.md", "quick-jump.min.js"]:
        (source / leftover).write_text("", encoding="utf-8")
    (source / "Glados-Cli.html").write_text(MODULE, encoding="utf-8")
    (source / "index.html").write_text(MODULE, encoding="utf-8")
    (source / "src" / "Glados.Cli.html").write_text(SOURCE, encoding="utf-8")
    return source


class Rewrite(unittest.TestCase):
    def test_leaves_out_mathjax_and_google_fonts(self) -> None:
        page = api_reference.rewrite_page(MODULE, "glados-1.0.0")
        self.assertNotIn("MathJax", page)
        self.assertNotIn("googleapis", page)
        self.assertIn('<script src="haddock-bundle.min.js"', page)
        self.assertIn('<link href="linuwial.css"', page)

    def test_links_other_packages_on_hackage_and_keeps_the_others(self) -> None:
        page = api_reference.rewrite_page(MODULE, "glados-1.0.0")
        self.assertIn('href="https://hackage.haskell.org/package/base-4.20.2.0/docs/Prelude.html#t:String"', page)
        self.assertIn('href="https://hackage.haskell.org/package/containers-0.7/docs/Data-Map-Internal.html#t:Map"', page)
        for kept in ['href="Glados-Cli.html#v:main"', 'href="#t:Mode"', 'href="http://www.haskell.org/haddock/"']:
            self.assertIn(kept, page)

    def test_links_from_the_source_pages_too(self) -> None:
        page = api_reference.rewrite_page(SOURCE, "glados-1.0.0")
        self.assertIn('href="https://hackage.haskell.org/package/base-4.20.2.0/docs/Data-String.html#t:IsString"', page)
        self.assertIn('href="../Glados-Cli.html"', page)

    def test_refuses_to_send_the_package_itself_to_hackage(self) -> None:
        with self.assertRaises(ValueError):
            api_reference.rewrite_page('<a href="../glados-1.0.0/Glados-Cli.html">x</a>', "glados-1.0.0")


class Build(unittest.TestCase):
    def test_copies_the_pages_and_what_they_use_and_finds_nothing_wrong(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            output = Path(directory) / "api"
            self.assertEqual(api_reference.build(haddock_directory(Path(directory)), output), [])
            shipped = sorted(f.relative_to(output).as_posix() for f in output.rglob("*") if f.is_file())
            self.assertEqual(shipped, sorted([*api_reference.ASSETS, "Glados-Cli.html", "index.html", "src/Glados.Cli.html"]))

    def test_replaces_an_older_reference(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            output = Path(directory) / "api"
            output.mkdir()
            (output / "Stale.html").write_text("", encoding="utf-8")
            api_reference.build(haddock_directory(Path(directory)), output)
            self.assertFalse((output / "Stale.html").exists())


class Problems(unittest.TestCase):
    def found(self, html: str, css: str = "") -> list[str]:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "index.html").write_text("", encoding="utf-8")
            (root / "page.html").write_text(html, encoding="utf-8")
            (root / "style.css").write_text(css, encoding="utf-8")
            return api_reference.problems(root)

    def test_accepts_local_files_fragments_hackage_and_haddock(self) -> None:
        html = (
            '<link href="style.css" rel="stylesheet"><a href="index.html#x">i</a><a href="#y">y</a>'
            '<a href="https://hackage.haskell.org/package/base-4.20.2.0/docs/Prelude.html">p</a><a href="http://www.haskell.org/haddock/">h</a>'
        )
        self.assertEqual(self.found(html), [])

    def test_finds_what_loads_from_elsewhere(self) -> None:
        self.assertEqual(self.found('<script src="https://cdn.example/x.js"></script>'), ["page.html: <script> https://cdn.example/x.js loads from elsewhere"])
        self.assertEqual(self.found('<link rel="stylesheet" href="https://fonts.example/css">'), ["page.html: <link> https://fonts.example/css loads from elsewhere"])
        self.assertEqual(self.found('<img src="//images.example/x.png">'), ["page.html: <img> //images.example/x.png loads from elsewhere"])
        self.assertEqual(self.found("", "a { background: url(https://images.example/x.png) }"), ["style.css: url() loads from elsewhere"])

    def test_finds_links_to_other_sites_and_to_nothing(self) -> None:
        self.assertEqual(self.found('<a href="https://example.com/">x</a>'), ["page.html: <a> https://example.com/ loads from elsewhere"])
        self.assertEqual(self.found('<a href="+">+</a>'), ["page.html: <a> + names no file"])
        self.assertEqual(self.found('<a href="../outside.html">x</a>'), ["page.html: <a> ../outside.html leaves the directory"])

    def test_finds_inline_scripts_styles_and_handlers(self) -> None:
        self.assertEqual(self.found("<script>alert(1)</script>"), ["page.html: inline script"])
        self.assertEqual(self.found('<p style="color: red">x</p>'), ["page.html: inline style or event handler"])
        self.assertEqual(self.found("<style>p {}</style>"), ["page.html: inline style or event handler"])
        self.assertEqual(self.found('<a href="#x" onclick="go()">x</a>'), ["page.html: inline style or event handler"])


if __name__ == "__main__":
    unittest.main()
