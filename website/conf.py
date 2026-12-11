"""BenchPlot documentation rendered with the upstream scverse theme."""

from pathlib import Path

project = "BenchPlot"
copyright = "2026, Ethan Shen"
release = next(line.split(": ", 1)[1] for line in
               (Path(__file__).resolve().parents[1] / "DESCRIPTION").read_text().splitlines()
               if line.startswith("Version: "))
html_title = "BenchPlot"
html_theme = "scverse"
html_theme_options = {
    "accent": "#2171B5",
    "show_ecosystem_dropdown": False,
    "secondary_sidebar_items": ["page-toc"],
    "footer_start": ["benchplot-footer"],
}
source_repository = "https://github.com/EthanShenx/BenchPlot"
html_baseurl = "https://ethanshenx.github.io/BenchPlot/"
html_static_path = [str(Path(__file__).parent / "_static")]
templates_path = [str(Path(__file__).parent / "_templates")]
html_css_files = ["benchplot.css"]
html_js_files = [("benchplot-figures.js", {"defer": "defer"})]
html_show_sourcelink = False
html_copy_source = False
exclude_patterns = []
nitpicky = True
