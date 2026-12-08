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
