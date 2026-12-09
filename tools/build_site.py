"""Render pkgdown's evaluated R documentation with the official scverse theme.

Usage: python tools/build_site.py --input .pkgdown --output docs
Requires Pandoc and website/requirements.txt. R remains the documentation source.
"""

import argparse
import re
from pathlib import Path
import shutil
import subprocess
import tempfile
import sys
from urllib.parse import urlsplit, unquote

from bs4 import BeautifulSoup


def convert_page(path, source, input_dir):
    """Keep semantic content, code, images and anchors from a pkgdown page."""
    soup = BeautifulSoup(path.read_text(), "html.parser")
    main = soup.find("main")
    if main is None:
        return None
    for element in main.select(".anchor, .source, .source-link, button, script"):
        element.decompose()
    # reStructuredText cannot nest inline code inside a hyperlink label.
    for code in list(main.find_all("code")):
        if code.find_parent("pre") is None and (code.find("a") or code.find_parent("a")):
            code.unwrap()
    if path.name == "LICENSE.html":
        main.find("h1").string = "MIT license"
    for container in list(main.find_all("div")):
        container.unwrap()
    for pre in main.find_all("pre"):
        # Pandoc recognises the R language on the code element.
        code = pre.find("code")
        if code:
            code["class"] = ["r"]
            pre.attrs = {}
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
                toctree(path, ["/articles/benchplot", "/articles/gallery", "/articles/variations", "/articles/icons"], "Learn BenchPlot")
                toctree(path, ["/reference/index", "/news/index"], "Reference")
                toctree(path, ["/authors", "/LICENSE", "/LICENSE-text"], "Project")
            elif str(relative) == "reference/index.rst":
                entries = sorted(
                    f"{p.stem} </{p.relative_to(source).with_suffix('').as_posix()}>"
                    for p in pages if p.parent == path.parent and p != path
                )
                toctree(path, entries, "Functions", after_title=True)
            elif str(relative) == "articles/index.rst":
                # Kept at its published URL, with the two articles linked above.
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
        (output_dir / ".nojekyll").touch()
        validate_site(output_dir)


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
    if len(gallery.select("article img")) != 4:
        raise ValueError("The gallery must contain all four example plots.")
    print(f"Validated {len(pages)} pages, including links, anchors and gallery images.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    build(args.input.resolve(), args.output.resolve())
