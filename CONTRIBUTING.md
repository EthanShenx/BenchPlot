# Contributing to BenchPlot

Read the [Contributing guide](https://ethanshenx.github.io/BenchPlot/articles/contributing.html) for setup, tests and documentation checks.

Use a branch, preserve the compact defaults, and include a reproducible example for behavioral changes. Public controls need an executable customization recipe and argument coverage in `tools/docs-cases.R`. Run `Rscript tools/docs-build.R`, `Rscript tools/docs-audit.R`, and the relevant R tests before opening a pull request.

Report bugs and proposals through [GitHub issues](https://github.com/EthanShenx/BenchPlot/issues). Never include credentials or local environment files.


The [API compatibility policy](API.md) defines patch-release guarantees. Run
`Rscript tools/release-audit.R` and `python3 tools/asset-audit.py` alongside the
package checks. See the [release review](https://github.com/EthanShenx/BenchPlot/blob/main/design/release/0.5.0.md) for CRAN gates.
