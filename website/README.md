# Documentation website

The published site uses the official scverse-doc Sphinx theme from PyPI under
its MPL-2.0 licence. BenchPlot sets its name, blue accent and attribution footer
through the theme's supported options. The upstream theme, scripts and fonts
are installed as dependencies. See https://github.com/scverse/scverse-doc.

Roxygen documentation and vignettes remain the content sources. The documentation
landing page is website/index.rst and is independent of README.
Pkgdown evaluates the R examples and generates HTML. tools/build_site.py
converts its semantic content to reStructuredText with Pandoc and renders it
with Sphinx. Search and section navigation use Sphinx's parsed documents.
Published page paths, anchors, PDF/SVG downloads and pkgdown alias redirects
are retained.

To reproduce from the repository root, install the R package and its suggested
packages, Pandoc and Python 3.13, then run the following commands in a Python
virtual environment.

```sh
python -m pip install -r website/requirements.txt
Rscript tools/docs-build.R
Rscript tools/docs-audit.R
Rscript -e 'pkgdown::build_site_github_pages(dest_dir = ".pkgdown", install = FALSE)'
python tools/build_site.py --input .pkgdown --output docs
python tools/test-docs-site.py
python -m http.server --directory docs
```

GitHub Actions performs this build and deploys docs to GitHub Pages on pushes
to main. Python dependencies belong only to the website build.

The sidebar has four groups: Getting started, Guides, Reference and Project.
tools/docs-cases.R is the source of customization recipes; tools/docs-build.R
generates the self-contained article and argument coverage CSV. CI checks every
public argument and verifies one figure per recipe. Old gallery URLs are retained,
and former long-tutorial anchors route to their new guide sections.
