# API stability for BenchPlot 0.6

BenchPlot is pre-1.0. The 0.6 release records the current contract for its 28
exported functions, their argument order/defaults and three registered S3 methods.
Patch releases preserve this contract. A future minor release may change it,
with migration guidance in NEWS; new functionality should prefer additive optional
arguments and retain existing defaults. This is a compatibility policy, not a
promise that every internal object is stable.

## Supported contracts

* Compose plots with `benchplot()` and the documented `+` components. Input is
  wide, with unique method identifiers within each optional section. Raw input
  measurements are preserved; scoring and aggregation remain explicit.
* `bench_data()` reports logical method/metric indices plus identifying columns,
  raw measurements, normalized utilities and ranks. `section` and `raw_text`
  appear when relevant. Use column names and cell identifiers; do not infer
  physical matrix positions or dataset bands from indices.
* All six layouts share scoring. Boxplot and ridgeline layouts accept
  distributions stored as numeric list columns, which `bench_data()` reports as
  medians with the original vectors in `samples`. Squares can map a separate
  input column to size. The dot grid uses fill and centred raw labels for bubble
  cells and gives them a fixed diameter. Shapes,
  labels, palettes and guides follow their documented controls. Snapshot updates
  require an intentional visual-design change and review.
* Adding scales, layouts or legends updates only explicitly supplied settings.
  `NULL` clears optional overrides; `reset = TRUE` restores constructor defaults.
  Groups are added, not replaced. Edit the original group to change its metrics.
* Custom geometries receive the documented cell fields, mapped fill/area/length
  and theme, and return a grid grob. Missing cells are handled before callbacks.
* `bench_grob()` returns a grid grob; `bench_save()` writes PDF, SVG or PNG and
  invisibly returns its filename. Sizes are in inches. Output fonts and exact
  raster pixels can vary with devices and installed fonts.
* Icon names and aliases remain supported within patch releases. Catalogue rows,
  file locations and additional metadata columns can grow; use `bench_icon()`
  and `bench_icons()` rather than constructing installed paths or assuming a row
  count. Logo licences remain separate from the code licence.

## Internal details

The nested lists inside plot/components, `layout_spec`, generated grob child
names, measured physical coordinates, caches and unexported functions are
implementation details. Rebuild plots from source data/scripts when upgrading;
serialized specifications are not a cross-version storage format.

## Review and enforcement

`tools/api-contract.dput` records public signatures, defaults and S3 registrations.
`Rscript tools/release-audit.R` checks this baseline, package metadata, and runnable
examples/return documentation for every exported function. A deliberate API
change must update the baseline with an appropriate version and NEWS explanation.
Behavioral tests and reviewed vector snapshots enforce semantics beyond signatures.
The 0.5 release review found no signature/default change during release preparation;
it added missing runnable examples and clarified guide documentation.
