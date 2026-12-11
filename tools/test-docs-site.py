"""Focused checks for the new documentation structure and migration behavior."""

import tempfile
import struct
import unittest
from pathlib import Path

from bs4 import BeautifulSoup
from build_site import SITE_NAV, PLOT_GUIDES, LEGACY_ANCHORS, convert_page, finish_pages


class DocumentationTests(unittest.TestCase):
    def test_requested_navigation(self):
        self.assertEqual(
            [(title, [label for label, _ in entries]) for title, entries in SITE_NAV],
            [
                ("Getting started", ["Installation", "Quickstart"]),
                ("Guides", ["Workflow", "Benchmark table", "Criterion matrix", "Sectioned symbol plot",
                            "Boxplot panels", "Ridgeline panels", "Labelled dot grid", "Customization options"]),
                ("Reference", ["API"]),
                ("Project", ["Release notes", "Contributing", "Citation", "GitHub"]),
            ],
        )

    def test_six_plotting_options_have_independent_sources(self):
        repository = Path(__file__).resolve().parent.parent
        self.assertEqual([title for title, _ in PLOT_GUIDES],
                         ["Benchmark table", "Criterion matrix", "Sectioned symbol plot",
                          "Boxplot panels", "Ridgeline panels", "Labelled dot grid"])
        for title, route in PLOT_GUIDES:
            article = repository / "vignettes/articles" / (Path(route).name + ".Rmd")
            text = article.read_text()
            self.assertIn(f'title: "{title}"', text)
            for heading in ("Choose this option", "Data format", "Create the plot", "Read the plot",
                            "Display options", "Legends", "Export"):
                self.assertIn(f"## {heading}", text)
            self.assertIn("library(BenchPlot)", text)
            self.assertIn("benchplot(d,", text)
            self.assertIn("bench_save(p,", text)
            self.assertIn('read.csv("benchmark.csv", check.names = FALSE', text)
            self.assertIn("/ 25.4", text)
            self.assertIn("inches", text)
            self.assertIn("reset = TRUE", text)
            self.assertIn("Rscript", text)

    def test_conversion_preserves_code_languages(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = root / "source"
            source.mkdir()
            path = root / "input" / "articles" / "example.html"
            path.parent.mkdir(parents=True)
            path.write_text(
                '<main><h1>Example</h1>'
                '<pre class="sourceCode bash"><code>git clone repository</code></pre>'
                '<pre class="downlit sourceCode r">\n<code class="sourceCode R"><span>'
                '<a href="https://example.org">library</a>(BenchPlot)</span></code></pre>'
                '<pre class="sourceCode bibtex"><code>@Manual{BenchPlot}</code></pre>'
                '</main>'
            )
            result = convert_page(path, source, root / "input").read_text()
            for language in ("bash", "r", "bibtex"):
                self.assertIn(f".. code:: {language}", result)

    def test_article_header_metadata_is_removed(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = root / "source"
            source.mkdir()
            path = root / "input" / "articles" / "example.html"
            path.parent.mkdir(parents=True)
            path.write_text(
                '<main><div class="page-header"><h1>Guide</h1>'
                '<small class="dont-index">Source: example.Rmd</small>'
                '<div class="d-none name">example.Rmd</div></div><p>Useful content.</p></main>'
            )
            result = convert_page(path, source, root / "input").read_text()
            self.assertNotIn("example.Rmd", result)
            self.assertIn("Useful content.", result)

    def test_function_and_release_titles(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = root / "source"
            source.mkdir()
            for relative, title in (("reference/index.html", "API"), ("news/index.html", "Release notes")):
                path = root / "input" / relative
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text("<main><h1>Old title</h1></main>")
                result = convert_page(path, source, root / "input").read_text()
                self.assertIn(title, result)
                self.assertNotIn("Old title", result)

    def test_lazy_images_reserve_space_without_changing_display_width(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            # Only the PNG signature and IHDR dimensions are read by the finisher.
            (root / "plot.png").write_bytes(b"\x89PNG\r\n\x1a\n" + b"\0" * 8 + struct.pack(">II", 800, 600))
            path = root / "index.html"
            path.write_text('<html><body><article><img src="plot.png" style="width: 400px;"></article></body></html>')
            finish_pages(root)
            first = path.read_text()
            finish_pages(root)
            self.assertEqual(path.read_text(), first)
            img = BeautifulSoup(first, "html.parser").find("img")
            self.assertEqual((img["width"], img["height"]), ("800", "600"))
            self.assertEqual(img["style"], "width: 400px; height: auto;")

    def test_legacy_routes_and_lazy_images(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            path = root / "articles" / "benchplot.html"
            path.parent.mkdir()
            path.write_text('<html><body><article><img src="first.png"><img src="second.png"></article></body></html>')
            finish_pages(root)
            finish_pages(root)
            soup = BeautifulSoup(path.read_text(), "html.parser")
            images = soup.select("article img")
            self.assertIsNone(images[0].get("loading"))
            self.assertEqual(images[1]["loading"], "lazy")
            self.assertEqual(images[1]["decoding"], "async")
            self.assertEqual(images[1].parent["href"], "second.png")
            self.assertEqual(images[1].parent["title"], "Open figure at full resolution")
            self.assertEqual(len(soup.select("#benchplot-legacy-anchors")), 1)
            script = soup.find("script", id="benchplot-legacy-anchors").string
            self.assertIn("location.replace", script)
            self.assertIn(LEGACY_ANCHORS["row-background-greys"], script)
            self.assertIn("installation.html", script)


if __name__ == "__main__":
    unittest.main()
