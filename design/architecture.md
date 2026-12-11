# Design and implementation plan

An input row identifies one evaluated method or configuration. Input columns hold measurements and metadata. BenchPlot exposes five plotting options that share a grammar and data model. The four original references informed the benchmark table option.

| Reference | Reading task | Design decision |
| --- | --- | --- |
| 1 | Compare summaries and individual measurements while recovering exact values | Support adjacent summary bars and circles with optional raw labels. Give each group a palette. |
| 2 | Scan identifiers, categorical attributes and quantities across the same records | Share row stripes and ordering across metadata and quantitative columns. Use a common baseline within each bar column. Keep the MVP axes continuous. |
| 3 | Compare overall and family-level performance with many detailed metrics | Allow different geometries within a group and contiguous nested header spans. Rotate metric labels as needed. |
| 4 | Read score magnitude and relative standing independently | Train area and fill independently. Distinguish missing values, measured zero and tied ranks. Identify repeated method variants with unique configuration IDs. |

## Architecture

1. Validate a wide data frame and compose a lightweight S3 specification with ordered groups. Keep the input values intact.
2. Build a long, inspectable cell table with raw, normalized and rank values. Keep composite score creation explicit and separate from drawing.
3. Train per-group scales and derive keys from the same domains and mappings used in cells.
4. Allocate aligned rows, nested header spans and space for labels and guides. Render grid primitives and accept a user callback returning a grob.
5. Export with device-specific writers. Install the built archive, render deterministic examples, check scoring edge cases and compare a reference SVG.
6. Publish examples, a worked vignette, API documentation and automated package checks. Future work includes interval estimates and paginated tables.

## Dependencies

[Grid grobs and viewports](https://stat.ethz.ch/R-manual/R-devel/library/grid/html/grid.grob.html) support inspectable text and shapes and exact cell alignment. Reuse grid, base R ranking and grDevices colour interpolation and devices. Use svglite optionally for editable SVG text.
[ggplot2 area scales](https://ggplot2.tidyverse.org/reference/scale_size.html) motivate proportional area with a true zero. The benchmark layout and per-group training can be expressed directly without building a faceted plot.
[ComplexHeatmap annotations](https://jokergoo.github.io/ComplexHeatmap-reference/book/heatmap-annotations.html) motivate independent annotation columns and composable graphics. Clustering and a heatmap matrix are optional concepts for benchmarks, so ComplexHeatmap is not a runtime dependency.


## Default figure proportions

The NicheTrans reference is the primary visual target. Its seven-row body spans about 365 pixels, with a row pitch of roughly 52 pixels and a header about one row tall. The implementation uses a 4.3 mm row pitch, 9 pt regular Helvetica, a thin outline and a maximum bubble diameter of 92% of the pitch. Bar endpoints are unbacked, so a zero bar leaves the grey or white stripe visible. A dashed rule separates a leading summary bar from the remaining metrics in a group. Metadata and metric labels share the bottom baseline. Colour keys precede the area key, and guides wrap when the table is narrow.

Default chromatic values come from RColorBrewer. Named sequential palettes use the dark end for low numeric values. Cells sample the nearest supplied swatch; the palette key presents the source ramp with these same stops. Size still represents area, and zero is an empty position in the key. The exact font file used in the source screenshot is unknown.


## Three independent plotting options (0.4.0)

Each option has a standalone guide, linked directly from Guides and the plot
chooser in Quickstart. Each guide owns its input example, plot composition,
interpretation, display-control table, customized figure, legend behavior and
export instructions:

* `vignettes/articles/benchmark-table.Rmd`: method rows and grouped metric columns.
* `vignettes/articles/criterion-matrix.Rmd`: criterion rows and method columns.
* `vignettes/articles/sectioned-symbols.Rmd`: dataset sections and progressive symbols.

The shared customization catalogue supplements these guides rather than acting
as their prerequisite. The site build checks that every guide includes all
required usage/display sections and two evaluated plot figures.

The default table stays in `build_table_layout()` / `draw_table()`, preserving its
vector snapshot. `bench_layout()` selects alternate arrangements implemented in
`styles.R` and `render-styles.R`. They reuse the original score table, trained
scales, measured text/icon caches, bar-break renderer and guide system. A layout
entry maps a logical (method, metric) cell to a physical rectangle; transposition
never modifies measurements. Parent metric groups become strip tracks in matrices.

`benchplot(section = ...)` defines the experimental partition independently of
appearance. Identifiers must be unique per section. Dataset order follows first
appearance and row sorting is local to each block. `bench_data()` normalizes and
ranks within blocks and reports section labels. Raw fill domains train over all
sections, while rank domains use the largest block size. Aggregation remains an
explicit preprocessing step: subset by dataset when observed normalization is
wanted; fixed reference bounds provide comparable utility values across datasets.

Square area is exactly proportional to its mapped fraction. Adaptive symbols
retain a dot at zero and become progressively squarer throughout the mapped size
scale. Corner radius decreases continuously relative to side length; threshold
sets the fraction at which square corners are reached, rather than switching
shape at a cutoff. Area is proportional to 0.025 + 0.975 * the mapped fraction.
Side lengths compensate for the changing corner area, avoiding a size jump. Combined Worse/Better guides are generated only for
matching normalized fill/area domains and breaks with one shared shape threshold;
independent channels and individual-channel guide titles retain separate keys. Symbols remain
vector primitives. No plotting dependency was added.


## Incremental edits and usability corrections (0.5.0)

Scale, layout and legend constructors retain their defaults for first use and
record which arguments were explicitly supplied. Adding a component patches
only those fields; `NULL` clears an optional override and `reset = TRUE`
replaces that component with its constructor defaults before applying arguments.
A reset layout therefore uses the constructor's table default unless a type is
supplied. Theme patches keep their existing semantics. Changing group metrics
or geometry requires editing the original declaration; group addition never
silently replaces evidence or encodings.

`bench_legend(titles = ...)` changes combined symbol-guide titles by group name
without modifying the channel scales. Individual scale titles still deliberately
separate channels. Geometry-aware guide measurement uses the same symbol side
lengths as drawing, includes unlabelled glyphs, and reserves a small gap between
marks and between titles and marks. Separate normalized symbol-area keys use
three labelled marks by default; joint keys keep six progression marks.

Explicit metric labels are verbatim. For implicit minimized labels the default
cue is `(lower)`, with `direction_label = "none"` or `"text"` as alternatives.
Default guide titles name their encoded quantity: utility, normalized score,
raw score or rank. Diagnostics cite input rows before sorting and offer concrete
recovery steps. Logical `bench_data()` indices remain independent of physical
matrix transposition and dataset bands.

The correction suite checks all three layouts and guide placements, partial
updates, explicit clearing/reset, retained raw data and import recovery. Public
API replays also compare exported SVG colours and explicit labels. These are
regression checks of a simulated first-use audit, not a human usability study.

## Distribution panels (0.6.0)

Boxplot and ridgeline layouts share the existing cell table, scales, geometry
rendering and grid export. A numeric list column stores repeated runs. The cell
table retains the input vectors and uses medians for scoring and ranking.
Each distribution panel trains a raw axis across its methods or uses explicit
metric bounds. Boxplots show quartiles, Tukey whiskers and observations.
Ridgelines share a kernel bandwidth and height normalization within each metric.
Scalar bars use the same trained length mapping for cells and panel ticks.
Summary badges print raw numbers, and squares can map an independent input column
to area with a reversible size scale.
