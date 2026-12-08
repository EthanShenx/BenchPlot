# BenchPlot

BenchPlot is an R package for comparing methods across multiple metrics in a single aligned table. Each metric group specifies its geometry, score direction and visual channels. The renderer uses native grid graphics for editable figures.

![Two test distributions compared using outlined score bars, labelled bubbles and bottom legends](man/figures/paired-tasks.png)

The default layout follows the supplied NicheTrans figure. One grey header spans the method metadata. Coloured group headers sit directly above alternating grey and white rows. Column names run vertically below the table. The footer reads from left to right in group order, followed by a shared circle-area key.

The paired-task example uses synthetic measurements under two test distributions. Bar length and fill show the observed-range normalized summary. Circle area and the adjacent three-decimal label show the individual score on a fixed 0–1 scale. Dark blue, red and orange mark the low ends of the three palettes. All coloured marks and header fills in the gallery use RColorBrewer swatches. Each palette strip shows the source ramp. [Figure script](https://github.com/EthanShenx/BenchPlot/blob/main/inst/examples/paired-tasks.R) · [PDF](https://github.com/EthanShenx/BenchPlot/blob/main/man/figures/paired-tasks.pdf) · [SVG](https://github.com/EthanShenx/BenchPlot/blob/main/man/figures/paired-tasks.svg)

## Classification with resource metrics

![Synthetic classification benchmark with utility bars, accuracy bubbles and resource columns](man/figures/classifiers.png)

In this synthetic classifier example, numbers beside shapes are raw measurements. The overall bar is a weighted utility. Circle area shows the score on a fixed 0–1 scale and colour shows the within-metric rank. Resource bars grow with better efficiency. A missing recall measurement appears as `NA`. [Figure script](https://github.com/EthanShenx/BenchPlot/blob/main/inst/examples/classifiers.R) · [PDF](https://github.com/EthanShenx/BenchPlot/blob/main/man/figures/classifiers.pdf) · [SVG](https://github.com/EthanShenx/BenchPlot/blob/main/man/figures/classifiers.svg)

## Install

```r
# From GitHub (R >= 4.1)
install.packages("remotes")
remotes::install_github("EthanShenx/BenchPlot", build_vignettes = TRUE)
```

## Build a figure

```r
library(BenchPlot)

d <- data.frame(
  Method = c("A", "B", "C"), Backend = c("CPU", "GPU", "CPU"),
  AUROC = c(.84, .93, .89), F1 = c(.79, .88, .82), Time = c(3, 8, NA)
)

p <- benchplot(d, "Method", order_by = "AUROC", decreasing = TRUE) +
  bench_annotation("Backend") +
  bench_group("Accuracy", c("AUROC", "F1"), bench_geom_bubble(TRUE),
              size = "raw", fill = "rank") +
  bench_scale_size("Accuracy", limits = c(0, 1)) +
  bench_group("Resources", "Time", bench_geom_bar(TRUE),
              direction = "minimize", palette = "Teals")
p
bench_data(p)
bench_save(p, "benchmark.svg")
```

## Angles, categorical text and broken bars

![Rotated labels, green one-stage entries, binary GPU marks and a broken runtime scale](man/figures/cell-controls.png)

The runtime bars share a break from 20 to 925 seconds. Every observed endpoint stays visible, with its raw time printed beside the bar. Validation dots show values and held-out dots use area alone. Green text identifies single-stage training, and the GPU column distinguishes yes, no and missing. [Runnable example](https://github.com/EthanShenx/BenchPlot/blob/main/inst/examples/cell-controls.R) · [PDF](https://github.com/EthanShenx/BenchPlot/blob/main/man/figures/cell-controls.pdf) · [SVG](https://github.com/EthanShenx/BenchPlot/blob/main/man/figures/cell-controls.svg)

| Control | Example |
| --- | --- |
| Rotate bottom labels | `theme_bench(label_angle = 32.5)`. Negative angles lean the other way. |
| Show yes/no as signs | `bench_annotation("GPU", binary = TRUE)`. Logical, yes/no and 1/0 values are accepted. |
| Colour one category | `bench_annotation("Training", colours = c("One Stage" = "#238B45"))`. Other values use the theme ink. The same options work with `bench_geom_text()` in a metric group. |
| Toggle raw values | `bench_geom_bubble(labels = FALSE)` hides dot values. `bench_geom_bar(labels = TRUE)` shows bar values. |
| Omit an empty range | Use `length_by = "raw"` in the bar group, then add `bench_scale_length("Runtime", omit = c(20, 925))`. The interval is expressed in the units of the length channel. |

## Score semantics

| Value | Definition |
| --- | --- |
| `raw` (alias `score`) | Original measurement in its own units. Optional cell labels show this value. |
| `normalized` | Within-metric min–max transformation, reversed for minimize. Supply named `bounds` for a fixed reference across figures. An observed constant maps to 0.5. |
| `rank` | Within-metric rank, best = 1. Competition ranking is the default. Ties can also use average or maximum rank. |

Each group trains its own scales. Size and length default to normalized values. For absolute raw areas or lengths, choose `"raw"` and set common limits when comparing figures. `bench_aggregate()` creates explicit weighted utilities from normalized metrics. Its default propagates missing inputs. See the [worked vignette](https://github.com/EthanShenx/BenchPlot/blob/main/vignettes/benchplot.Rmd) for the available-case option and a custom grid glyph.

## Numerical optimization example

![Synthetic solver comparison with method metadata, heatmap, bubbles, ranks and exact runtimes](man/figures/solvers.png)

Residual colour shows within-column rank, bubble area shows success rate, and the two convergence columns show iteration rank and raw runtime respectively. [Figure script](https://github.com/EthanShenx/BenchPlot/blob/main/inst/examples/solvers.R) · [PDF](https://github.com/EthanShenx/BenchPlot/blob/main/man/figures/solvers.pdf) · [SVG](https://github.com/EthanShenx/BenchPlot/blob/main/man/figures/solvers.svg)

## Reproduce

Install the package, then run `Rscript --vanilla tools/gallery.R` from the checkout. All four examples use fixed synthetic observations. For development, install the suggested packages and run `devtools::test()` and `devtools::check()`. Build the reference site with `pkgdown::build_site()`. The [design notes](https://github.com/EthanShenx/BenchPlot/blob/main/design/architecture.md) record the visual analysis, software choices and roadmap.
