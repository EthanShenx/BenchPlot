# BenchPlot

A grammar of benchmark visualization in R. Give BenchPlot one row per method and one column per metric, then combine bars, bubbles, heatmaps, ranks and text in a single figure. Each metric group can use its own scales, palette and definition of better performance.

![Seven classifiers compared across in-domain and shifted test sets, with summary bars and labelled score bubbles](man/figures/paired-tasks.png)

In this synthetic benchmark, boosted trees retain high specificity under distribution shift (0.952 to 0.937), while sensitivity drops from 0.838 to 0.726. Circle area and the adjacent number show each score on a fixed 0–1 scale. The bars summarize performance relative to the observed range across methods. [R script](https://github.com/EthanShenx/BenchPlot/blob/main/inst/examples/paired-tasks.R) · [Editable SVG](https://github.com/EthanShenx/BenchPlot/blob/main/man/figures/paired-tasks.svg)

## Installation

Install from GitHub with R 4.1 or later.

```r
install.packages("remotes")  # once
remotes::install_github("EthanShenx/BenchPlot")
```

## Your first benchmark

```r
library(BenchPlot)

results <- data.frame(
  Method  = c("Centroid", "Linear SVM", "Boosted trees"),
  AUROC   = c(0.71, 0.82, 0.95),
  F1      = c(0.65, 0.78, 0.86),
  Seconds = c(2, 14, 44)
)

p <- benchplot(results, method = "Method") +
  bench_group("Accuracy", c("AUROC", "F1"), geom = "bubble",
              size = "raw", fill = "rank", palette = "Blues") +
  bench_scale_size("Accuracy", limits = c(0, 1)) +
  bench_group("Runtime", "Seconds", geom = bench_geom_bar(labels = TRUE),
              direction = "minimize", length_by = "raw", palette = "Oranges")

print(p)
bench_save(p, "benchmark.pdf")  # .svg and .png also supported
```

Here, circle area shows the raw accuracy score, colour shows rank within each metric (1 is best), and bar length shows elapsed seconds. Use `bench_data(p)` to inspect raw values, direction-aware normalized scores and ranks side by side. Use `bench_aggregate()` to calculate a weighted composite explicitly.

## Gallery

These 14 plots use synthetic data. Select a plot to open it at full size. [Documentation gallery](https://ethanshenx.github.io/BenchPlot/index.html#example-figures) · [Showcase R script](inst/examples/showcase.R) · [Compact benchmark R examples](inst/examples/compact-benchmarks.R)

<table>
  <tr>
    <td align="center" width="33%"><a href="man/figures/showcase-search-under-load.png"><img src="man/figures/showcase-search-under-load.png" alt="Search methods with language logos, ranked retrieval bubbles and a broken latency axis." width="260"></a></td>
    <td align="center" width="33%"><a href="man/figures/showcase-forecast-horizons.png"><img src="man/figures/showcase-forecast-horizons.png" alt="Error and training-time bars beside black sparklines with red points, rank labels and a coverage heatmap." width="260"></a></td>
    <td align="center" width="33%"><a href="man/figures/showcase-developer-experience.png"><img src="man/figures/showcase-developer-experience.png" alt="Tools in columns with implementation logos, rubric squares, category strips and an overall score row." width="260"></a></td>
  </tr>
  <tr>
    <td align="center" width="33%"><a href="man/figures/showcase-edge-inference.png"><img src="man/figures/showcase-edge-inference.png" alt="Holdout heatmaps, resource-headroom bars, engine logos and budget-utility symbols." width="260"></a></td>
    <td align="center" width="33%"><a href="man/figures/showcase-classification-drift.png"><img src="man/figures/showcase-classification-drift.png" alt="Three dataset bands align classifier logos, progressive utility symbols and latency bars." width="260"></a></td>
    <td align="center" width="33%"><a href="man/figures/showcase-solver-scale-up.png"><img src="man/figures/showcase-solver-scale-up.png" alt="Two problem sizes with efficiency heatmaps, residual-rank symbols and convergence labels." width="260"></a></td>
  </tr>
  <tr>
    <td align="center" width="33%"><a href="man/figures/compact-rank-colours.png"><img src="man/figures/compact-rank-colours.png" alt="A compact benchmark table with rank-coloured bubbles, summary bars, vertical metric labels and guides on the right." width="260"></a></td>
    <td align="center" width="33%"><a href="man/figures/compact-ranked-datasets.png"><img src="man/figures/compact-ranked-datasets.png" alt="Four datasets with names on the left, top-three ranks inside bubbles, overall bars and square rank badges." width="260"></a></td>
    <td align="center" width="33%"><a href="man/figures/showcase-build-latency.png"><img src="man/figures/showcase-build-latency.png" alt="Boxplots for cold and warm builds and time saved, with language logos and rank badges." width="260"></a></td>
  </tr>
  <tr>
    <td align="center" width="33%"><a href="man/figures/showcase-robust-regression.png"><img src="man/figures/showcase-robust-regression.png" alt="Boxplots and observed runs compare clean and corrupted target error, with median-change badges." width="260"></a></td>
    <td align="center" width="33%"><a href="man/figures/showcase-image-compression.png"><img src="man/figures/showcase-image-compression.png" alt="Throughput and similarity densities with output-size bars and rank squares." width="260"></a></td>
    <td align="center" width="33%"><a href="man/figures/showcase-request-bursts.png"><img src="man/figures/showcase-request-bursts.png" alt="Quiet and burst latency ridges with signed queueing changes, engine logos, completion bars and retry badges." width="260"></a></td>
  </tr>
  <tr>
    <td align="center" width="33%"><a href="man/figures/showcase-clustering-agreement.png"><img src="man/figures/showcase-clustering-agreement.png" alt="Six labelled metric dots, implementation logos and a weighted utility bar for each method." width="260"></a></td>
    <td align="center" width="33%"><a href="man/figures/showcase-route-planning.png"><img src="man/figures/showcase-route-planning.png" alt="Signed travel-time changes in blue and red dots alongside on-time and budget bars." width="260"></a></td>
    <td width="33%"></td>
  </tr>
</table>

The following examples also use synthetic data. Each script reproduces its figure.

### Accuracy versus resource use

![Classifier utility, discrimination scores, fitting time and peak memory aligned by method](man/figures/classifiers.png)

Boosted trees lead on weighted utility, while nearest centroid fits in one second and uses the least memory. Longer resource bars indicate better efficiency, with raw seconds and megabytes printed alongside. [R script](https://github.com/EthanShenx/BenchPlot/blob/main/inst/examples/classifiers.R)

### Numerical optimization

![Six solvers compared by residual rank, success rate, iteration rank and elapsed time](man/figures/solvers.png)

Newton and trust region both succeed on 97% of runs. The residual heatmap and iteration ranks distinguish them, and the final column reports elapsed seconds. [R script](https://github.com/EthanShenx/BenchPlot/blob/main/inst/examples/solvers.R)

### Categories and broken bars

![Green single-stage training labels, GPU availability signs and a broken runtime scale](man/figures/cell-controls.png)

Green text identifies single-stage training. The GPU column distinguishes yes (+), no (−) and missing (NA). A double slash marks the shared runtime break between 20 and 925 seconds. [R script](https://github.com/EthanShenx/BenchPlot/blob/main/inst/examples/cell-controls.R)

### Repeated runs and overall rank

![Horizontal boxplots showing individual benchmark runs with an overall rank badge for each method](man/figures/benchmark-boxplots.png)

Use `bench_layout("boxplot")` to compare quartiles and individual runs on raw metric axes. Matching colours link each method to its rank badge. [Guide](vignettes/articles/boxplot-panels.Rmd) · [R script](inst/examples/distribution-panels.R)

### Distribution shapes and holdout scores

![Grouped ridgelines and bars with summary squares and separate rank colour and area keys](man/figures/benchmark-ridgelines.png)

Use `bench_layout("ridgeline")` to align densities with scalar metrics. Each distribution metric has its own palette, with darker ridges for higher medians. Square colour shows mean rank, and larger squares indicate lower rank variability. [Guide](vignettes/articles/ridgeline-panels.Rmd) · [R script](inst/examples/distribution-panels.R)

### Labelled dot grid

![Raw benchmark scores centred inside coloured dots with angled metric headings and dashed row separators](man/figures/benchmark-dot-grid.png)

Use `bench_layout("dotgrid")` to show raw scores inside equal-sized dots alongside an optional column of overall-score bars. Colour shows relative performance within each metric. [Guide](vignettes/articles/dot-grid.Rmd) · [R script](inst/examples/dot-grid.R)

## Customize the figure

The compact layout above remains the default. Expand an option to see one comparison figure using the same synthetic data. [Reproducible R examples](https://github.com/EthanShenx/BenchPlot/blob/main/inst/examples/variations.R)

<details>
<summary><strong>Dark headers</strong> — dark Brewer colours with white text</summary>

```r
theme_bench(header_style = "dark")
```

![Default light headers compared with dark headers and white text](man/figures/variation-headers.png)

</details>

<details>
<summary><strong>Corner radius</strong> — square, capsule or rounded headers and bars</summary>

```r
theme_bench(header_radius = 0.8)  # millimetres; 0 gives square corners
bench_geom_bar(radius = 0.6)
```

![Default capsule headers and square bars compared with square headers and custom corner radii](man/figures/variation-corners.png)

</details>

<details>
<summary><strong>Decimal places</strong> — set precision for individual metrics</summary>

```r
bench_group("Accuracy", c("Accuracy", "F1"),
            decimals = c(Accuracy = 3, F1 = 1))
```

![Default significant digits compared with three decimals for accuracy, one for F1 and zero for time](man/figures/variation-decimals.png)

</details>

<details>
<summary><strong>Bar values</strong> — place labels inside or outside</summary>

```r
bench_geom_bar(labels = TRUE, label_position = "inside")  # or "outside"
```

Short bars place values outside for readability. Bar labels remain off by default.

![Bar values outside compared with inside labels and an automatic outside fallback for short bars](man/figures/variation-values.png)

</details>

<details>
<summary><strong>Local icons</strong> — replace metadata text or metric glyphs</summary>

```r
icons <- c(CPU = "cpu.png", GPU = "gpu.svg")
bench_annotation("Device", icons = icons)
bench_group("Hardware", "Device", bench_geom_icon(icons))
```

PNG, JPEG and SVG paths are supported; SVG icons are rasterized when embedded.

![Device names compared with CPU and GPU icons in metadata and a metric group](man/figures/variation-icons.png)

</details>

<details>
<summary><strong>Legends</strong> — bottom, top or right placement</summary>

```r
bench_legend(position = "right")  # also "bottom" (default) or "top"
```

![The same benchmark with legends below, above and to the right of the table](man/figures/variation-legends.png)

</details>

<details>
<summary><strong>Missing values</strong> — NA, dash, cross or empty, with a chosen colour</summary>

```r
theme_bench(na_label = "\u00d7", na_colour = "#CB181D")  # Brewer red
# na_label also accepts "NA", "-" or ""
```

![Missing values shown as NA, a red dash, a red cross and an empty cell](man/figures/variation-missing.png)

</details>

<details>
<summary><strong>Colour scales</strong> — reverse palettes, select Brewer swatches and choose mapping</summary>

```r
bench_scale_fill("Accuracy", reverse = TRUE)
bench_scale_fill("Accuracy", palette_range = c(3, 7), mapping = "continuous")
# mapping = "discrete" uses individual swatches
```

![Default Blues compared with reversal and selected Brewer swatches mapped discretely or continuously](man/figures/variation-colours.png)

</details>

## Reproduce and extend

With BenchPlot installed, run `Rscript --vanilla tools/gallery.R` from the repository root to regenerate the gallery figures, or `Rscript --vanilla tools/variations.R` for the eight comparison sheets. Both export PDF, SVG and PNG. The worked vignette covers metric bounds, missing values, nested groups and custom grid graphics. [Worked vignette](https://github.com/EthanShenx/BenchPlot/blob/main/vignettes/benchplot.Rmd) · [MIT license](https://github.com/EthanShenx/BenchPlot/blob/main/LICENSE.md)
