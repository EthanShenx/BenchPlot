"""Render pkgdown's evaluated R documentation with the official scverse theme.

Usage: python tools/build_site.py --input .pkgdown --output docs
Requires Pandoc and website/requirements.txt. R remains the documentation source.
"""

import argparse
import csv
import json
import re
from pathlib import Path
import shutil
import struct
import subprocess
import tempfile
import sys
from collections import Counter
from urllib.parse import urlsplit, unquote

from bs4 import BeautifulSoup


PLOT_GUIDES = [
    ("Benchmark table", "/articles/benchmark-table"),
    ("Criterion matrix", "/articles/criterion-matrix"),
    ("Sectioned symbol plot", "/articles/sectioned-symbols"),
    ("Boxplot panels", "/articles/boxplot-panels"),
    ("Ridgeline panels", "/articles/ridgeline-panels"),
    ("Labelled dot grid", "/articles/dot-grid"),
]

SITE_NAV = [
    ("Getting started", [
        ("Installation", "/articles/installation"),
        ("Quickstart", "/articles/benchplot"),
    ]),
    ("Guides", [
        ("Workflow", "/articles/workflow"),
        *PLOT_GUIDES,
        ("Customization options", "/articles/customization"),
    ]),
    ("Reference", [("API", "/reference/index")]),
    ("Project", [
        ("Release notes", "/news/index"),
        ("Contributing", "/articles/contributing"),
        ("Citation", "/articles/citation"),
        ("GitHub", "https://github.com/EthanShenx/BenchPlot"),
    ]),
]

# Older public tutorial links remain useful after splitting the long article.
LEGACY_ANCHORS = {
    "install-and-load": "installation.html",
    "define-the-comparison": "workflow.html",
    "assign-channels-independently": "workflow.html",
    "audit": "workflow.html",
    "extend-one-cell-at-a-time": "customization.html#custom-geometry-components",
    "style-categories-and-use-a-broken-length-scale": "customization.html#broken-bar-length-scale",
    "adjust-the-appearance": "customization.html",
    "dark-headers": "customization.html#dark-headers",
    "row-background-greys": "customization.html#row-background-greys",
    "independent-header-colours": "customization.html#method-header-background",
    "corner-radius": "customization.html#header-corner-radius",
    "per-metric-decimal-places": "customization.html#per-metric-decimal-places",
    "values-inside-bars": "customization.html#bar-value-placement",
    "icons-from-local-files": "customization.html#local-icon-files",
    "built-in-language-logos": "customization.html#built-in-language-logos",
    "legend-placement": "customization.html#legend-placement",
    "missing-value-markers": "customization.html#missing-value-marker",
    "colour-scale-controls": "customization.html#continuous-or-discrete-colour-mapping",
    "save-and-reproduce": "customization.html#export",
}

SUPPORTING_PAGES = {
    "articles/gallery.rst", "articles/variations.rst", "articles/icons.rst",
    "authors.rst", "LICENSE.rst", "LICENSE-text.rst", "CONTRIBUTING.rst", "API.rst",
}


def convert_page(path, source, input_dir):
    """Keep semantic content, code, images and anchors from a pkgdown page."""
    soup = BeautifulSoup(path.read_text(), "html.parser")
    main = soup.find("main")
    if main is None:
        return None
    for element in main.select(".anchor, .source, .source-link, .d-none, button, script"):
        element.decompose()
    if path.relative_to(input_dir).as_posix().startswith("articles/"):
        for element in main.select(".page-header small"):
            element.decompose()
    # reStructuredText cannot nest inline code inside a hyperlink label.
    for code in list(main.find_all("code")):
        if code.find_parent("pre") is None and (code.find("a") or code.find_parent("a")):
            code.unwrap()
    if path.name == "LICENSE.html":
        main.find("h1").string = "MIT license"
    title = {"reference/index.html": "API", "news/index.html": "Release notes"}.get(
        path.relative_to(input_dir).as_posix()
    )
    if title:
        main.find("h1").string = title
    for container in list(main.find_all("div")):
        container.unwrap()
    for pre in main.find_all("pre"):
        # Preserve shell commands and BibTeX instead of labelling every block R.
        code = pre.find("code")
        if code:
            classes = pre.get("class", []) + code.get("class", [])
            languages = [c.removeprefix("language-").lower() for c in classes]
            # Downlit nests spans and links inside code. Flatten their text so
            # Pandoc retains the language instead of producing an untyped block.
            code.string = code.get_text()
            language = next((c for c in languages if c in {
                "r", "bash", "sh", "bibtex", "python", "json", "yaml"
            }), "text")
            code["class"] = [language]
            code.extract()
            pre.clear()
            pre.attrs = {"class": [language]}
            pre.append(code)
    result = subprocess.run(
        ["pandoc", "--from=html", "--to=rst", "--wrap=none"],
        input=main.decode_contents(), text=True, capture_output=True, check=True,
    ).stdout
    # HTML anchors are local to each page; Sphinx labels are global. Retain
    # published fragments without registering names such as "arguments" globally.
    result = re.sub(r"^\.\. _([^:]+):$", lambda m: '.. raw:: html\n\n   <span id="' + m[1] + '"></span>',
                    result, flags=re.MULTILINE)
    target = source / path.relative_to(input_dir).with_suffix(".rst")
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(result)
    return target


def toctree(path, entries, caption=None, after_title=False):
    text = "\n\n.. toctree::\n   :hidden:\n   :maxdepth: 1\n"
    if caption:
        text += f"   :caption: {caption}\n"
    text += "\n" + "".join(f"   {entry}\n" for entry in entries)
    original = path.read_text()
    if after_title:
        title = re.search(r"(?m)^.+\n=+\n", original)
        path.write_text(original[:title.end()] + text + original[title.end():])
    else:
        path.write_text(original + text)


def build(input_dir, output_dir):
    with tempfile.TemporaryDirectory(prefix="benchplot-sphinx-") as temporary:
        source = Path(temporary) / "source"
        source.mkdir()
        shutil.copy2("website/home-figures.html", source / "home-figures.html")
        # pkgdown copies all figure formats and evaluates the tutorial plots.
        # Preserve their relative paths for existing bookmarks and downloads.
        for path in input_dir.rglob("*"):
            if path.is_file() and path.suffix.lower() in {".png", ".svg", ".pdf"}:
                dest = source / path.relative_to(input_dir)
                dest.parent.mkdir(parents=True, exist_ok=True)
                shutil.copy2(path, dest)
        pages = []
        redirects = []
        for path in sorted(input_dir.rglob("*.html")):
            if path.relative_to(input_dir).as_posix() == "articles/showcase.html":
                continue
            target = convert_page(path, source, input_dir)
            if target:
                pages.append(target)
            elif 'http-equiv="refresh"' in path.read_text() or "http-equiv='refresh'" in path.read_text():
                redirects.append(path)
        for path in pages:
            if path.stem != "index":
                continue
            relative = path.relative_to(source)
            if str(relative) == "index.rst":
                # The documentation landing page is independent of README.
                path.write_text(Path("website/index.rst").read_text())
                for caption, entries in SITE_NAV:
                    toctree(path, [f"{label} <{target}>" for label, target in entries], caption)
            elif str(relative) == "reference/index.rst":
                entries = sorted(
                    f"{p.stem} </{p.relative_to(source).with_suffix('').as_posix()}>"
                    for p in pages if p.parent == path.parent and p != path
                )
                toctree(path, entries, "Functions", after_title=True)
            elif str(relative) == "articles/index.rst":
                # Kept at its published URL; navigation is defined above.
                path.write_text(":orphan:\n\n" + path.read_text())
        for relative in SUPPORTING_PAGES:
            path = source / relative
            if path.exists():
                path.write_text(":orphan:\n\n" + path.read_text())
        for name in ("404.rst",):
            path = source / name
            if path.exists():
                path.write_text(":orphan:\n\n" + path.read_text())
        subprocess.run(
            [sys.executable, "-m", "sphinx", "-E", "-W", "--keep-going", "-b", "html",
             "-c", "website", str(source), str(output_dir)], check=True,
        )
        # Sphinx relocates referenced images. Keep original download paths too.
        for path in source.rglob("*"):
            if path.is_file() and path.suffix.lower() in {".png", ".svg", ".pdf"}:
                dest = output_dir / path.relative_to(source)
                dest.parent.mkdir(parents=True, exist_ok=True)
                shutil.copy2(path, dest)
        for path in redirects:
            dest = output_dir / path.relative_to(input_dir)
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(path, dest)
        # Old bookmarks lead to the figures in their new home.
        (output_dir / "articles/showcase.html").write_text(
            '<!doctype html><html lang="en"><head><meta charset="utf-8">'
            '<meta http-equiv="refresh" content="0; url=../index.html#example-figures">'
            '<title>Example figures | BenchPlot</title></head><body>'
            '<a href="../index.html#example-figures">Example figures on the BenchPlot homepage</a>'
            '</body></html>\n'
        )
        finish_pages(output_dir)
        (output_dir / ".nojekyll").touch()
        validate_site(output_dir)


def finish_pages(root):
    """Keep the long visual catalogue responsive and old bookmarks functional."""
    for path in root.rglob("*.html"):
        if "_static" in path.parts:
            continue
        soup = BeautifulSoup(path.read_text(), "html.parser")
        for i, img in enumerate(soup.select("article img")):
            # Reserve the intrinsic ratio before lazy images arrive. Without
            # this, loading earlier plots moves an already-followed TOC anchor.
            source = urlsplit(img.get("src", ""))
            asset = (path.parent / unquote(source.path)).resolve()
            if not source.scheme and not source.netloc and asset.is_file() and root.resolve() in asset.parents:
                with asset.open("rb") as image_file:
                    header = image_file.read(24)
                if header[:8] == b"\x89PNG\r\n\x1a\n" and len(header) == 24:
                    width, height = struct.unpack(">II", header[16:24])
                    img["width"], img["height"] = str(width), str(height)
                    style = re.sub(r"(?:^|;)\s*height\s*:[^;]*", "", img.get("style", "")).strip("; ")
                    img["style"] = (style + "; " if style else "") + "height: auto;"
            img["decoding"] = "async"
            if i:
                img["loading"] = "lazy"
            if img.find_parent("a") is None:
                link = soup.new_tag("a", href=img["src"])
                link["class"] = ["image-reference"]
                link["target"] = "_blank"
                link["rel"] = "noopener"
                link["title"] = "Open figure at full resolution"
                img.wrap(link)
        if path.relative_to(root).as_posix() == "articles/benchplot.html":
            existing = soup.find(id="benchplot-legacy-anchors")
            if existing:
                existing.decompose()
            script = soup.new_tag("script")
            script["id"] = "benchplot-legacy-anchors"
            script.string = (
                "const benchplotLegacy = " + json.dumps(LEGACY_ANCHORS) + ";\n"
                "const benchplotAnchor = decodeURIComponent(location.hash.slice(1));\n"
                "if (benchplotLegacy[benchplotAnchor]) "
                "location.replace(benchplotLegacy[benchplotAnchor]);\n"
            )
            soup.body.append(script)
        path.write_text(str(soup))


def validate_site(root):
    """Fail deployment on broken local assets, page links or anchor targets."""
    pages = {
        path.resolve(): BeautifulSoup(path.read_text(), "html.parser")
        for path in root.rglob("*.html") if "_static" not in path.parts
    }
    for path, soup in pages.items():
        for tag in soup.select("[href], [src]"):
            url = urlsplit(tag.get("href") or tag.get("src"))
            if url.scheme or url.netloc:
                continue
            target = (path.parent / unquote(url.path)).resolve() if url.path else path
            if target.is_dir():
                target = target / "index.html"
            if not target.exists():
                raise ValueError(f"Broken target in {path}: {url.geturl()}")
            if url.fragment and target in pages and not pages[target].find(id=unquote(url.fragment)):
                raise ValueError(f"Broken anchor in {path}: {url.geturl()}")
    reference = pages[(root / "reference/index.html").resolve()]
    if not reference.find("a", href="benchplot.html"):
        raise ValueError("The function index must link to the generated benchplot page.")
    gallery = pages[(root / "articles/gallery.html").resolve()]
    if len(gallery.select("article img")) != 9:
        raise ValueError("The gallery must contain all nine example plots.")
    home = pages[(root / "index.html").resolve()]
    cards = home.select("#example-figures .benchplot-figures__list > li")
    layouts = Counter(card.get("data-layout") for card in cards)
    expected_layouts = Counter(table=2, matrix=2, sectioned=4, boxplot=2, ridgeline=2, dotgrid=2)
    if layouts != expected_layouts:
        raise ValueError(f"Unexpected homepage figures by layout: {dict(layouts)}")
    if len({img.get("src") for card in cards for img in card.select("img")}) != len(cards):
        raise ValueError("Every homepage example must show a distinct figure.")
    nav = home.select_one("nav.bd-links")
    if nav is None:
        raise ValueError("Missing documentation navigation.")
    captions = [s.get_text(strip=True) for s in nav.select(".caption-text")]
    if captions != [caption for caption, _ in SITE_NAV]:
        raise ValueError(f"Unexpected TOC groups: {captions}")
    for caption, entries in SITE_NAV:
        heading = nav.find("span", class_="caption-text", string=caption)
        group = heading.find_parent("p").find_next_sibling("ul")
        labels = [li.find("a", recursive=False).get_text(" ", strip=True)
                  for li in group.find_all("li", recursive=False)]
        if labels != [label for label, _ in entries]:
            raise ValueError(f"Unexpected entries in {caption}: {labels}")
    for title, route in PLOT_GUIDES:
        guide = pages[(root / (route.lstrip("/") + ".html")).resolve()]
        if guide.find("h1").get_text(" ", strip=True).rstrip(" #") != title:
            raise ValueError(f"Unexpected plotting guide title: {route}")
        for section in ("choose-this-option", "data-format", "create-the-plot", "read-the-plot",
                        "display-options", "legends", "export"):
            if guide.find(id=section) is None:
                raise ValueError(f"Missing {section} in plotting guide: {route}")
        for section in ("create-the-plot", "display-options"):
            if len(guide.find(id=section).select("img")) != 1:
                raise ValueError(f"Expected one figure in {section}: {route}")
    customization = pages[(root / "articles/customization.html").resolve()]
    with Path("tools/docs-coverage.csv").open() as file:
        recipes = {row["section"] for row in csv.DictReader(file)}
    for recipe in recipes:
        section = customization.find("section", id=recipe)
        if section is None or len(section.find_all("img")) != 1:
            raise ValueError(f"Customization recipe requires exactly one figure: {recipe}")
    for target in LEGACY_ANCHORS.values():
        url = urlsplit(target)
        page = (root / "articles" / url.path).resolve()
        if page not in pages or (url.fragment and not pages[page].find(id=url.fragment)):
            raise ValueError(f"Broken legacy tutorial destination: {target}")
    print(f"Validated {len(pages)} pages, the requested TOC, {len(recipes)} illustrated "
          "customization recipes, legacy links and assets.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    build(args.input.resolve(), args.output.resolve())
