# Design and implementation plan

A row identifies one evaluated method or configuration. A column identifies a measured quantity or a row attribute. The four supplied figures use the same alignment for different purposes.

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
