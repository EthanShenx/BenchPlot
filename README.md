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

Use `bench_layout("dotgrid")` to show raw scores inside equal-sized dots. Colour shows relative performance within each metric. [Guide](vignettes/articles/dot-grid.Rmd) · [R script](inst/examples/dot-grid.R)

## Reproduce and extend

With BenchPlot installed, run `Rscript --vanilla tools/gallery.R` from the repository root to regenerate the gallery figures as PDF, SVG and PNG. The worked vignette covers metric bounds, missing values, nested groups and custom grid graphics. [Worked vignette](https://github.com/EthanShenx/BenchPlot/blob/main/vignettes/benchplot.Rmd) · [MIT license](https://github.com/EthanShenx/BenchPlot/blob/main/LICENSE.md)
