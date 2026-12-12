# BenchPlot 0.6.0

* Customize compact benchmark tables with left-side dataset labels, top or bottom metric headings, category headers and group rules. Label top ranks inside bubbles, tune bubble area ranges and show ranks in square badges.
* Add boxplot and ridgeline panel templates. Align repeated observations, scalar bars and summary cells on method rows with per-metric axes.
* Add `bench_layout("dotgrid")` for labelled, equal-sized dots with angled metric headings and dashed row separators. BenchPlot now has six plotting templates.
* Add `bench_geom_distribution()` for numeric run vectors and `bench_geom_badge()` for numeric summaries. `bench_data()` reports distribution medians and preserves the supplied run vectors.
* Let square area use a separate input column through `bench_geom_square(size_column = ...)`. Use `bench_scale_size(reverse = TRUE)` when smaller values should produce larger marks.

# BenchPlot 0.5.0

* Prepare the first versioned GitHub release with a documented API compatibility contract, maintainer receiving address, copyright metadata and full executable help examples.
* Extend CI to R-devel, oldrel-1 and minimum-R core checks, with automated API and asset-provenance audits. Record package-name availability and remaining CRAN asset-licensing review items.

* Preserve existing layout, scale and legend settings during incremental edits. Explicit `NULL` clears optional overrides; `reset = TRUE` restores constructor defaults.
* Rename combined symbol guides with `bench_legend(titles = ...)` without splitting channels. Space keys using rendered glyph extents and add title clearance; separate normalized symbol-area keys now default to three labelled marks.
* Replace ambiguous implicit `(min)` direction cues with `(lower)`, preserve explicit metric labels verbatim, and add `theme_bench(direction_label = ...)` for full or hidden cues.
* Clarify default legend titles to distinguish utility, normalized score, raw score and rank.
* Report typo suggestions, available columns, invalid measurement values and input rows, duplicate identifiers and group replacement guidance.
* Expand all three standalone guides with CSV adaptation, incremental editing, millimetre exports and preview-device troubleshooting. Clarify logical cell indices and rank direction, and illustrate every new control.

# BenchPlot 0.4.1

* Document the benchmark table, criterion matrix and sectioned symbol plot as three independent plotting options, each with its own standalone usage, display, legend and export guide.

* Correct adaptive symbols to become progressively squarer as mapped size improves, including intermediate values. The default normalized size follows metric direction. Corner roundness changes continuously; threshold now sets where square corners are fully reached, with default 1.
* Compensate symbol side lengths for corner area, preserving the size encoding through the shape progression. Cells and legend glyphs use the same progression.
* Update the tutorial, gallery exports and visual regression snapshot to illustrate the corrected encoding.

# BenchPlot 0.4.0

* Add criterion-by-method matrices with top method labels, coloured row-group strips and independent summary heatmap rows through `bench_layout("matrix")`.
* Add stacked dataset comparisons with top metric labels and shared guides. `benchplot(section = ...)` permits repeated method labels between datasets and computes normalization and ranks within each dataset.
* Add area-scaled squares and adaptive dot/circle/rounded-square symbols. Compatible normalized symbol channels share a compact Worse-to-Better legend; independent channels retain their own guides.
* Preserve the default table layout and existing visual snapshot. All arrangements use the native grid renderer and support vector export, missing cells, metadata, icons and custom geometries.

# BenchPlot 0.3.0

* Organize documentation into Getting started, Guides, Reference and Project, with an audited visual catalogue covering every public argument.

* Bundle fourteen programming-language logos as transparent 1024-pixel PNGs and SVG sources, with offline access through `bench_icon()` and `bench_icons()`.
* Preserve brand colours and package source, attribution and licence notices for every logo. Use built-ins in metadata columns or icon geometries through the existing API.
* Read PNG icons as native rasters to reduce memory use, and render SVG icons at 1024 pixels before embedding.
* Install the lightweight png reader with BenchPlot so bundled logos work without a separate reader installation. SVG reading retains its optional rsvg dependency.

# BenchPlot 0.2.2

* Control method, metric group and parent header backgrounds independently with `method_header_fill`, `group_header_fill` and `parent_header_fill`. Explicit colours use contrasting text, and per-group `header_fill` takes precedence.
* Row `stripe_fill` now affects rows only. Default header colours and the default figure remain unchanged.

# BenchPlot 0.2.1

* Choose neutral or blue-grey row backgrounds through `stripe_fill`. Neutral intensity remains adjustable with `grey()`; blue-grey supports #E5E5E9, #C5CAD7, #96A0B3 and #6E788D. The default stays #D9D9D9.

# BenchPlot 0.2.0

* Keep the existing default appearance, with optional dark headers and explicit header and bar corner radii.
* Specify per-metric decimal places and place bar values inside or outside. Short bars automatically use outside labels.
* Replace metadata and metric glyphs with local PNG, JPEG or SVG icons. SVG icons are rasterized for embedding.
* Place legends below, above or to the right of the table.
* Configure missing markers, including empty cells, and their colour.
* Reverse palettes, select Brewer swatch ranges and choose discrete or continuous mapping.
* Include eight reproducible variation comparison sheets.

# BenchPlot 0.1.2

* Rotate bottom labels by any finite angle, including negative and fractional degrees. The layout measures each line and includes the space its rotation needs.
* Break a bar length scale with `bench_scale_length(omit = c(low, high))`. Double slashes mark bars crossing the omitted interval.
* Map original category values to text colours and display binary columns as plus/minus signs in annotations or grouped text cells.
* Keep numeric and categorical inputs inspectable together through `bench_data()`.

# BenchPlot 0.1.1

* Adopt the NicheTrans reference layout with grey rows, compact outlined marks, vertical column labels and left-aligned bottom legends.
* Use RColorBrewer palettes, dark to pale as the numeric fill value increases. Existing named score scales therefore reverse their previous colour direction. Explicit colour vectors keep their order.
* Bubbles show raw values by default. Use `bench_geom_bubble(labels = FALSE)` for unlabelled circles, or `decimals = 3` for a fixed precision.
* Add an executable paired-task example with a shared area key and three group palettes.

# BenchPlot 0.1.0

* Compose benchmark tables with nested groups, metadata and five built-in cell geometries.
* Inspect raw, normalized and ranked observations, and calculate weighted utilities.
* Use independent colour, area and length scales with automatic guides.
* Extend cells with grid grobs and export PDF, SVG and PNG figures.
