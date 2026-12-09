# Design and implementation plan

An input row identifies one evaluated method or configuration. Input columns hold measurements and metadata. BenchPlot exposes three independent plotting options: benchmark table, criterion matrix and sectioned symbol plot. They share a grammar and data model while giving display rows, columns, headers and legends different roles. The four original references informed the benchmark table option.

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
6. Publish examples, a worked vignette, API documentation and automated package checks. Future work includes repeated-run uncertainty and paginated tables.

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
independent channels and user guide titles retain separate keys. Symbols remain
vector primitives. No plotting dependency was added.
