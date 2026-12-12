# Source of truth for the customization guide. Each recipe has executable code,
# one comparison figure and explicit coverage of public API arguments.
cases <- list()
recipe <- function(category, title, description, code, controls = character(),
                    panels = 'list("Default" = p, "Customized" = q)', columns = 1L) {
  id <- sub("-$", "", tolower(gsub("[^A-Za-z0-9]+", "-", title)))
  cases[[length(cases) + 1L]] <<- list(category = category, title = title, id = id,
    description = description, code = code, controls = controls, panels = panels, columns = columns)
}

recipe("Data and scoring", "Default comparison",
  "One row represents one unique method or configuration. Numeric metrics are declared in groups. Inspect raw, normalized and rank values with bench_data(); bench_grob() builds the grid object used for drawing. All measurements on this page are synthetic.",
  r"--(q <- benchplot(d, method = "Method") + accuracy + resources
bench_data(q)[, c("method", "metric", "raw", "normalized", "rank")])--",
  c("benchplot@data", "benchplot@method", "bench_group@name", "bench_group@metrics",
    "bench_group@geom", "bench_data@plot", "bench_grob@plot"),
  panels = 'list("Default appearance" = q)')

recipe("Data and scoring", "Row order",
  "Set order_by to an input column. decreasing = FALSE sorts ascending; TRUE sorts descending. Ties retain input order and missing values come last.",
  r"--(q <- benchplot(d, "Method", order_by = "Time", decreasing = TRUE) +
  accuracy + resources)--",
  c("benchplot@order_by", "benchplot@decreasing"))

recipe("Data and scoring", "Metric order",
  "Metrics appear in their declaration order, and groups appear in addition order. Reordering does not alter the measurements.",
  r"--(q <- benchplot(d, "Method") + resources +
  bench_group("Accuracy", c("Recall", "Precision", "F1", "AUROC"),
              bounds = quality_bounds, palette = "Blues"))--", "bench_group@metrics")

recipe("Data and scoring", "Metric direction",
  "Use maximize for higher-is-better and minimize for lower-is-better. Normalized bar length grows toward better performance in both cases. Raw values retain their original units.",
  r"--(q <- benchplot(d, "Method") +
  bench_group("Accuracy", "AUROC", bench_geom_bar(labels = TRUE),
              direction = "maximize", bounds = list(AUROC = c(0, 1)))
r <- benchplot(d, "Method") +
  bench_group("Runtime", "Time", bench_geom_bar(labels = TRUE),
              direction = "minimize", bounds = list(Time = c(0, 80)),
              palette = "Oranges"))--",
  "bench_group@direction",
  panels = 'list("Higher is better" = q, "Lower is better" = r)')

recipe("Data and scoring", "Normalization and reference bounds",
  "Fixed bounds make utilities comparable across benchmark runs. bench_normalize() returns a new vector; the original Time column remains intact. Constant observed metrics map to 0.5 and missing values stay missing. Values outside supplied bounds raise an error.",
  r"--(z <- d
z$Utility <- bench_normalize(z$Time, direction = "minimize", bounds = c(0, 100))
q <- benchplot(z, "Method") +
  bench_group("Measured time", "Time", bench_geom_bar(labels = TRUE),
              direction = "minimize", bounds = list(Time = c(0, 100)),
              palette = "Oranges") +
  bench_group("Derived utility", "Utility", "text"))--",
  c("bench_normalize@x", "bench_normalize@direction", "bench_normalize@bounds", "bench_group@bounds"),
  panels = 'list("Raw measurements and explicit derived scores" = q)')

recipe("Data and scoring", "Rank ties",
  "Rank 1 is best. min uses competition ranks, average averages tied positions, and max assigns their largest occupied position. Aster and Cedar share the same AUROC here.",
  r"--(bench_rank(d$AUROC, direction = "maximize", ties = "average")
q <- benchplot(d, "Method") + bench_group("Rank", "AUROC", "rank", ties = "min")
r <- benchplot(d, "Method") + bench_group("Rank", "AUROC", "rank", ties = "average")
s <- benchplot(d, "Method") + bench_group("Rank", "AUROC", "rank", ties = "max"))--",
  c("bench_rank@x", "bench_rank@direction", "bench_rank@ties", "bench_group@ties"),
  panels = 'list("min" = q, "average" = r, "max" = s)', columns = 3L)

recipe("Data and scoring", "Weighted aggregation",
  "Weights apply to direction-aware normalized metrics. Save the returned utility as a new column. A zero weight excludes a metric; at least one weight must be positive.",
  r"--(z <- d
z$Equal <- bench_aggregate(d, metrics = c("AUROC", "Time"),
  weights = c(1, 1), direction = c("maximize", "minimize"),
  bounds = list(AUROC = c(0, 1), Time = c(0, 80)), missing = "propagate")
z$Weighted <- bench_aggregate(d, metrics = c("AUROC", "Time"),
  weights = c(2, 1), direction = c("maximize", "minimize"),
  bounds = list(AUROC = c(0, 1), Time = c(0, 80)))
q <- benchplot(z, "Method") +
  bench_group("Overall", c("Equal", "Weighted"), bench_geom_bar(labels = TRUE),
    bounds = list(Equal = c(0, 1), Weighted = c(0, 1)), palette = "Purples"))--",
  c("bench_aggregate@data", "bench_aggregate@metrics", "bench_aggregate@weights",
    "bench_aggregate@direction", "bench_aggregate@bounds"),
  panels = 'list("Equal weights and a 2:1 quality emphasis" = q)')

recipe("Data and scoring", "Missing inputs in aggregation",
  "propagate returns NA when a positive-weight input is missing. available rescales weights over the observed metrics in each row. A row with no available inputs remains NA. Report this policy because methods may draw on different evidence.",
  r"--(z <- d
z$Propagate <- bench_aggregate(d, c("F1", "Memory"),
  direction = c("maximize", "minimize"), missing = "propagate")
z$Available <- bench_aggregate(d, c("F1", "Memory"),
  direction = c("maximize", "minimize"), missing = "available")
q <- benchplot(z, "Method") +
  bench_group("Overall", c("Propagate", "Available"), bench_geom_bar(labels = TRUE),
    bounds = list(Propagate = c(0, 1), Available = c(0, 1)), palette = "Purples"))--",
  "bench_aggregate@missing", panels = 'list("The missing-memory row exposes the policy" = q)')

recipe("Groups and geometries", "Metric display labels",
  "labels changes display names without renaming input columns. Named vectors can reorder labels safely; newline characters produce multiline labels.",
  r"--(q <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
    labels = c(AUROC = "ROC AUC", F1 = "F1\nscore", Precision = "PPV", Recall = "Sensitivity"),
    bounds = quality_bounds) + resources)--",
  "bench_group@labels")

recipe("Groups and geometries", "Nested group headers",
  "parent is a character path from the outermost header inward. Adjacent groups with a shared prefix share that band. name identifies the leaf group and is also the target for scales.",
  r"--(q <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
    parent = c("Evaluation", "Quality"), bounds = quality_bounds) +
  bench_group("Resources", c("Time", "Memory"), "bar",
    parent = c("Evaluation", "Cost"), direction = "minimize",
    bounds = resource_bounds, palette = "Oranges"))--",
  "bench_group@parent")

recipe("Groups and geometries", "Mixing cell geometries",
  "Choose bar, bubble, heatmap, text or rank; a list assigns a different geometry to each metric under one header. The icon and custom geometries have dedicated examples below.",
  r"--(q <- benchplot(d, "Method") +
  bench_group("Mixed marks", c("AUROC", "F1", "Precision", "Recall", "Time"),
    geom = list(bench_geom_bar(), bench_geom_bubble(), bench_geom_heatmap(),
                bench_geom_text(), bench_geom_rank()),
    direction = c("maximize", "maximize", "maximize", "maximize", "minimize"),
    bounds = c(quality_bounds, list(Time = c(0, 80)))))--",
  c("bench_geom_heatmap@", "bench_geom_text@colours"),
  panels = 'list("Bar, bubble, heatmap, numeric text and rank" = q)')

recipe("Groups and geometries", "Bubble value labels",
  "Bubble labels show raw values by default. Disable labels for a mark-only comparison; circle area and fill mappings are unchanged.",
  r"--(q <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
    bench_geom_bubble(labels = FALSE), bounds = quality_bounds) + resources)--",
  "bench_geom_bubble@labels")

recipe("Groups and geometries", "Bar value labels",
  "Bar labels are hidden by default. Enabling them displays measured values beside the bars, even when length encodes normalized utility.",
  r"--(q <- benchplot(d, "Method") + accuracy +
  bench_group("Resources", c("Time", "Memory"), bench_geom_bar(labels = TRUE),
    direction = "minimize", bounds = resource_bounds,
    labels = c("Time (s)", "Memory (MB)"), palette = "Oranges"))--",
  "bench_geom_bar@labels")

recipe("Groups and geometries", "Bar value placement",
  "Choose outside or inside. Inside values use contrasting text and move outside if a bar is too short; zero and broken bars follow the same rule.",
  r"--(r <- benchplot(d, "Method") + accuracy +
  bench_group("Runtime", "Time", bench_geom_bar(labels = TRUE),
    length_by = "raw", direction = "minimize", palette = "Oranges")
q <- benchplot(d, "Method") + accuracy +
  bench_group("Runtime", "Time", bench_geom_bar(labels = TRUE, label_position = "inside"),
    length_by = "raw", direction = "minimize", palette = "Oranges"))--",
  "bench_geom_bar@label_position",
  panels = 'list("Outside" = r, "Inside with short-bar fallback" = q)')

recipe("Groups and geometries", "Bar corner radius",
  "radius controls bar corners in millimetres. Zero preserves square bars; the renderer caps the radius at half the available width and height.",
  r"--(q <- benchplot(d, "Method") + accuracy +
  bench_group("Resources", c("Time", "Memory"), bench_geom_bar(radius = .6),
    direction = "minimize", bounds = resource_bounds,
    labels = c("Time (s)", "Memory (MB)"), palette = "Oranges"))--",
  "bench_geom_bar@radius")

recipe("Groups and geometries", "Geometry decimal places",
  "Set a fixed precision for a bubble or bar geometry. This changes printed raw values, not score transformations.",
  r"--(q <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
    bench_geom_bubble(decimals = 3), bounds = quality_bounds) +
  bench_group("Resources", c("Time", "Memory"), bench_geom_bar(labels = TRUE, decimals = 1),
    direction = "minimize", bounds = resource_bounds,
    labels = c("Time (s)", "Memory (MB)"), palette = "Oranges"))--",
  c("bench_geom_bar@decimals", "bench_geom_bubble@decimals"))

recipe("Groups and geometries", "Per-metric decimal places",
  "Group decimals overrides geometry precision. Supply a scalar, an ordered vector or a named vector for selected metrics. Unspecified metrics retain their defaults.",
  r"--(q <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
    bounds = quality_bounds, decimals = c(AUROC = 4, F1 = 1)) + resources)--",
  "bench_group@decimals")

recipe("Groups and geometries", "Custom geometry components",
  "draw receives one cell and returns a grid grob. channels declares which of fill, size and length the geometry uses, so matching scales and legends can be trained. Missing cells use the normal missing marker before the callback.",
  r"--(tick <- bench_geom_custom(function(cell) {
  grid::segmentsGrob(x0 = .1, x1 = .1 + .8 * cell$length, y0 = .5, y1 = .5,
    gp = grid::gpar(col = cell$fill, lwd = 3))
}, channels = c("fill", "length"))
q <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"), tick,
    bounds = quality_bounds) + resources)--",
  c("bench_geom_custom@draw", "bench_geom_custom@channels"))

recipe("Groups and geometries", "Square area geometry",
  "Square area is proportional to size. Zero draws no square; NA retains its missing marker. labels adds raw numbers and decimals fixes their precision. The size guide uses squares too.",
  r"--(r <- benchplot(d, "Method") +
  bench_group("Accuracy", "AUROC", bench_geom_square(), bounds = quality_bounds["AUROC"])
q <- benchplot(d, "Method") +
  bench_group("Accuracy", "AUROC", bench_geom_square(labels = TRUE, decimals = 2),
    bounds = quality_bounds["AUROC"]))--",
  c("bench_geom_square@labels", "bench_geom_square@decimals"),
  panels = 'list("Area-scaled squares" = r, "With raw values" = q)')
recipe("Groups and geometries", "Adaptive symbol geometry",
  "Symbols become progressively squarer as the mapped size increases, including intermediate scores. Area grows at the same time, with a small visible dot at zero and compensation for changing corner roundness. With the default normalized size, better scores become squarer even for lower-is-better metrics. threshold sets where corners finish straightening (default 1); labels and decimals control adjacent raw values. When all symbols in a group map colour and area to the same normalized scale, a combined Worse-to-Better key replaces the two separate guides. Independent channels keep separate keys.",
  r"--(z <- data.frame(Method = LETTERS[1:6], Score = seq(0, 1, length.out = 6))
r <- benchplot(z, "Method") + bench_group("Score", "Score", bench_geom_symbol(),
  bounds = list(Score = c(0, 1)))
q <- benchplot(z, "Method") + bench_group("Score", "Score",
  bench_geom_symbol(labels = TRUE, decimals = 1, threshold = .6),
  bounds = list(Score = c(0, 1))))--",
  c("bench_geom_symbol@labels", "bench_geom_symbol@decimals", "bench_geom_symbol@threshold"),
  panels = 'list("Progressively squarer across the full scale" = r, "Square corners reached at 0.6, with raw values" = q)')
recipe("Groups and geometries", "Layout arrangements",
  "The table remains the default. matrix transposes the display to metric rows and method columns, moves labels to the top and replaces group headers with colour strips. The measured data and scale mappings are identical in both arrangements. sectioned is illustrated below.",
  r"--(r <- matrix_base + theme_bench(cell_width = 5)
q <- matrix_base + bench_layout(type = "matrix") +
  theme_bench(stripe = FALSE, cell_width = 5, separators = FALSE))--",
  "bench_layout@type", panels = 'list("Default table" = r, "Criterion-by-method matrix" = q)')
recipe("Groups and geometries", "Matrix corner title",
  "title labels the corner above the criterion names. NULL uses theme_bench(method_header) in a matrix and leaves the corner empty in a sectioned layout. method_header_fill and header_style set its appearance.",
  'q <- matrix_plot + bench_layout("matrix", title = "Assessment")',
  "bench_layout@title", panels = 'list("Default corner title" = matrix_plot, "Custom title" = q)')
recipe("Groups and geometries", "Incremental layout edits and reset",
  "Only explicitly supplied layout fields change. A title-only edit preserves the plotting option, strip colours and section fill. NULL clears optional overrides; reset = TRUE restores constructor defaults before applying the new fields.",
  r"--(r <- matrix_plot + bench_layout(strip_colours = c(Accuracy = "#66C2A5"))
q <- r + bench_layout(title = "Revised assessment")
s <- q + bench_layout("matrix", reset = TRUE))--",
  "bench_layout@reset", panels = 'list("Title edit keeps strips" = q, "Explicit reset" = s)')
recipe("Groups and geometries", "Matrix row-group strips",
  "strip_colours maps declared group names to row strip colours. Other strips use the group header_fill or a palette swatch. Parent groups add outer strip tracks. Standard palette and scale settings continue to control the cells.",
  r"--(q <- matrix_plot + bench_layout("matrix", strip_colours =
  c(Accuracy = RColorBrewer::brewer.pal(8, "Set2")[1],
    Resources = RColorBrewer::brewer.pal(8, "Set2")[2])))--",
  "bench_layout@strip_colours", panels = 'list("Palette-derived strips" = matrix_plot, "Independent Brewer strip colours" = q)')
recipe("Groups and geometries", "Dataset sections",
  "section identifies datasets and selects the sectioned layout. Method IDs must be unique within a dataset and may repeat between datasets. Dataset order follows first appearance; order_by sorts within each dataset. Normalization and ranks are calculated separately for each section; fixed bounds keep utility scales comparable. Row striping restarts at each band, and top labels and legends are shared.",
  r"--(q <- benchplot(section_data, "Method", section = "Dataset") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision"), "symbol", palette = "Blues",
    bounds = quality_bounds[c("AUROC", "F1", "Precision")]) +
  bench_layout("sectioned") + theme_bench(label_angle = 40, cell_width = 5)
subset(bench_data(q), metric == "F1", select = c(section, method, raw, normalized, rank)))--",
  "benchplot@section", panels = 'list("Repeated methods, dataset-specific scores" = q)')
recipe("Groups and geometries", "Dataset band background",
  "section_fill changes dataset title bands independently of the grey row background. Band text automatically uses contrasting black or white. header_radius controls band corners. Metric palettes and the original table defaults stay unchanged.",
  r"--(q <- section_plot + bench_layout("sectioned",
  section_fill = RColorBrewer::brewer.pal(9, "Blues")[8]))--",
  "bench_layout@section_fill", panels = 'list("Default pale dataset bands" = section_plot, "Dark dataset bands with white text" = q)')

recipe("Groups and geometries", "Compact benchmark with rank colours",
  "Place annotation labels above the cells, draw dashed group rules, and omit the dataset band for a single panel. Rank governs fill while normalized score governs bubble area. A nonzero lower area keeps zero scores visible, and shorter bars add space between rows.",
  r"--(q <- benchplot(d, "Method") + bench_annotation("Stage") +
  bench_layout("sectioned", section_labels = "none", metadata_headers = TRUE,
               group_rules = "dashed") +
  bench_group("Accuracy", c("AUROC", "F1"), bench_geom_bubble(labels = FALSE),
              bounds = quality_bounds[c("AUROC", "F1")], fill = "rank", palette = "Greens") +
  bench_group("Resource use", "Time", bench_geom_bar(height = .55),
    direction = "minimize", bounds = resource_bounds["Time"], palette = "Oranges") +
  bench_scale_size("Accuracy", area_range = c(.07, .9), title = "Score") +
  theme_bench(cell_width = 7, na_label = "-"))--",
  c("bench_layout@section_labels", "bench_layout@metadata_headers",
    "bench_layout@group_rules", "bench_scale_size@area_range", "bench_geom_bar@height"))

recipe("Groups and geometries", "Dataset labels and rank badges",
  "Place dataset names to the left and metric labels at the bottom. Group titles sit above the metrics. Only top-three ranks are printed in bubbles, while every available overall rank appears in a square badge.",
  r"--(q <- benchplot(section_data, "Method", section = "Dataset") +
  bench_layout("sectioned", title = "Method", section_labels = "left",
    metric_labels = "bottom", group_headers = "fill", group_rules = "solid",
    section_colours = c(Simulation = "black", Experiment = "#225EA8")) +
  bench_group("Accuracy", c("AUROC", "F1"),
    bench_geom_bubble(labels = FALSE, rank_labels = 3),
    bounds = quality_bounds[c("AUROC", "F1")]) +
  bench_group("Rank", "Precision", bench_geom_rank(boxed = TRUE),
    fill = "rank", palette = "RdYlGn", labels = "Precision rank") +
  bench_legend(show = FALSE) +
  theme_bench(cell_width = 8, na_label = "-", label_angle = 45))--",
  c("bench_layout@metric_labels", "bench_layout@group_headers",
    "bench_layout@section_colours", "bench_geom_bubble@rank_labels", "bench_geom_rank@boxed"))

recipe("Groups and geometries", "Repeated runs and rank badges",
  "Supply one numeric vector of repeated observations per method. Method colours can link the boxes and badges, while the axis shows raw values. The badge prints a supplied number at the chosen precision.",
  r"--(runs <- data.frame(Method = c("Aster", "Birch", "Cedar"), Overall = c(2, 3, 1))
runs$Recall <- list(c(.6, .74, .85), c(.55, .56, .62), c(.59, .86, .95))
method_colours <- c(Aster = "#ADCDE2", Birch = "#F5CCA5", Cedar = "#A5CEC0")
q <- benchplot(runs, "Method") + bench_layout("boxplot") +
  bench_group("Repeated scores", "Recall",
    bench_geom_distribution(method_colours, breaks = c(0, .5, 1)), bounds = list(Recall = c(0, 1))) +
  bench_group("Overall", "Overall", bench_geom_badge(method_colours, decimals = 0), labels = "Rank"))--",
  c("bench_geom_distribution@colours", "bench_geom_distribution@breaks", "bench_geom_badge@colours",
    "bench_geom_badge@decimals"), panels = 'list("Observed runs and overall rank" = q)')

recipe("Groups and geometries", "Independent summary size",
  "Supply a separate column for square area. Reverse its scale to draw larger marks for smaller values. The legend still uses the original units.",
  r"--(runs <- data.frame(Method = c("Aster", "Birch", "Cedar"), MeanRank = c(1.5, 2.7, 1.8),
                   Spread = c(.8, .5, .3))
runs$Recall <- list(c(.6, .74, .85), c(.55, .56, .62), c(.59, .86, .95))
q <- benchplot(runs, "Method") + bench_layout("ridgeline") +
  bench_group("Repeated scores", "Recall", "distribution", bounds = list(Recall = c(0, 1))) +
  bench_scale_fill("Repeated scores", show = FALSE) +
  bench_group("Overall", "MeanRank", bench_geom_square(size_column = "Spread"),
    fill = "raw", size = "raw", labels = "Rank") +
  bench_scale_size("Overall", limits = c(0, 1), breaks = c(0, .5, 1), title = "Spread", reverse = TRUE) +
  bench_legend(position = "right"))--",
  c("bench_geom_square@size_column", "bench_scale_size@reverse"),
  panels = 'list("Rank colour and spread area" = q)')

# Each public theme field receives its own illustrated recipe.
theme_recipe <- function(title, description, code, parameter,
                          panels = 'list("Default" = p, "Customized" = q)', columns = 1L) {
recipe("Theme and layout", title, description, code, paste0("theme_bench@", parameter),
          panels = panels, columns = columns)
}
theme_recipe("Alternating row stripes", "stripe = FALSE removes alternate-row shading without changing headers or encodings.",
  'q <- p + theme_bench(stripe = FALSE)', "stripe")
theme_recipe("Row background greys",
  "stripe_fill affects rows only. Keep neutral grey at any intensity using grey(0) through grey(1), or choose one of the four blue-grey hex colours. White rows and all headers stay unchanged.",
  r"--(shades <- c("#D9D9D9", grey(.8), "#E5E5E9", "#C5CAD7", "#96A0B3", "#6E788D")
backgrounds <- lapply(shades, function(shade) p + theme_bench(stripe_fill = shade)))--",
  "stripe_fill", panels = 'setNames(backgrounds, c("Default #D9D9D9", "Neutral grey(0.8)", "#E5E5E9", "#C5CAD7", "#96A0B3", "#6E788D"))',
  columns = 2L)
theme_recipe("Paper background",
  "background colours the canvas and unstriped rows. The default is white. This example uses a light neutral paper.",
  'q <- p + theme_bench(background = "#F7F7F7")', "background")
theme_recipe("Text colour",
  "ink controls ordinary labels and values. Explicitly coloured category text and automatic contrasting header or inside-bar text retain their own settings.",
  'q <- p + theme_bench(ink = RColorBrewer::brewer.pal(9, "Blues")[9])', "ink")
theme_recipe("Rule and outline colour",
  "line colours header outlines, cell outlines, separators and the outer frame when enabled.",
  'q <- p + theme_bench(line = "#BDBDBD")', "line")
theme_recipe("Rounded header switch",
  "rounded_headers = FALSE makes square headers when header_radius is NULL. An explicit numeric radius takes precedence over this switch.",
  'q <- p + theme_bench(rounded_headers = FALSE)', "rounded_headers")
theme_recipe("Dark headers",
  "header_style = dark uses dark Brewer group bands and white text. Method and parent bands use dark grey. Row backgrounds and legends remain unchanged.",
  'q <- p + theme_bench(header_style = "dark")', "header_style")
theme_recipe("Header corner radius",
  "header_radius uses millimetres. NULL preserves capsule headers; zero is square. Bar radii are configured separately with bench_geom_bar().",
  'q <- p + theme_bench(header_radius = .8)', "header_radius")
theme_recipe("Method header title", "method_header renames the band spanning the method identifier and metadata.",
  'q <- p + theme_bench(method_header = "Implementation")', "method_header")
theme_recipe("Method header background",
  "method_header_fill overrides only the identifier band. NULL retains the current light/dark default; explicit fills use contrasting black or white text.",
  'q <- p + theme_bench(method_header_fill = "#252525")', "method_header_fill")
theme_recipe("Shared group header background",
  "group_header_fill overrides the palette-derived backgrounds of all metric group bands. It does not change cell colours or their legends.",
  'q <- p + theme_bench(group_header_fill = RColorBrewer::brewer.pal(9, "Greens")[3])',
  "group_header_fill")
theme_recipe("Parent header background",
  "parent_header_fill applies only to enclosing bands. It is independent of method headers, group headers and row stripes.",
  r"--(r <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
    parent = "Evaluation", bounds = quality_bounds) +
  bench_group("Resources", c("Time", "Memory"), "bar", parent = "Evaluation",
    direction = "minimize", bounds = resource_bounds,
    labels = c("Time (s)", "Memory (MB)"), palette = "Oranges")
q <- r + theme_bench(parent_header_fill = RColorBrewer::brewer.pal(9, "Purples")[3]))--",
  "parent_header_fill", panels = 'list("Default parent band" = r, "Custom parent band" = q)')
theme_recipe("Group separators", "separators toggles vertical lines between metric groups.",
  'q <- p + theme_bench(separators = FALSE)', "separators")
theme_recipe("Outer body border", "border adds a frame around the body without framing the legends or bottom labels.",
  'q <- p + theme_bench(border = TRUE)', "border")
theme_recipe("Font family",
  "family selects a font supported by the output device. Helvetica remains the default. Verify fonts at the final publication size on the machine used for export.",
  'q <- p + theme_bench(family = "Courier")', "family")
theme_recipe("Font size", "fontsize is the body size in points. Headers, numeric labels and guides scale with it; the layout measures the resulting text.",
  'q <- p + theme_bench(fontsize = 11)', "fontsize")
theme_recipe("Row height", "row_height sets a preferred minimum height in millimetres. Text size can require a larger minimum.",
  'q <- p + theme_bench(row_height = 6)', "row_height")
theme_recipe("Metric cell width", "cell_width sets the preferred minimum metric width in millimetres. Long headers and values may need more room.",
  'q <- p + theme_bench(cell_width = 18)', "cell_width")
theme_recipe("Metric direction labels",
  "auto adds (lower) to implicit lower-is-better labels. Explicit labels, including units, stay verbatim. none removes the cue; text appends the full phrase (lower is better), including to explicit labels. Direction and raw values never change.",
  r"--(q <- p + theme_bench(direction_label = "text")
r <- p + theme_bench(direction_label = "none"))--", "direction_label",
  panels = 'list("Automatic" = p, "Full direction cue" = q, "No cue" = r)')
theme_recipe("Column label angle",
  "label_angle accepts any finite number of degrees counterclockwise, including negative and fractional values. The layout reserves the rotated label extent.",
  'q <- p + theme_bench(label_angle = -35)', "label_angle")
theme_recipe("Default significant digits",
  "digits controls significant digits for raw numeric text and labels when no fixed geometry or per-metric decimals is set. It does not round stored data.",
  'q <- p + theme_bench(digits = 2)', "digits")
theme_recipe("Missing value marker",
  "na_label can be NA, a dash, a cross or an empty string. It applies consistently to metric cells, metadata and missing icons. Zero measurements retain their own encoding.",
  r"--(markers <- c("NA", "-", "\u00d7", "")
missing_plots <- lapply(markers, function(marker) p + theme_bench(na_label = marker)))--",
  "na_label", panels = 'setNames(missing_plots, c("NA", "Dash", "Cross", "Empty cell"))', columns = 2L)
theme_recipe("Missing value colour", "na_colour sets the marker colour independently of ordinary ink. NULL uses ink.",
  'q <- p + theme_bench(na_colour = RColorBrewer::brewer.pal(9, "Reds")[7])', "na_colour")

recipe("Visual channels and scales", "Per-group header colour",
  "A group's header_fill takes precedence over shared group_header_fill and light/dark styling. Text contrast is automatic. Cell palettes remain independent.",
  r"--(q <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
    bounds = quality_bounds, header_fill = RColorBrewer::brewer.pal(9, "Blues")[8]) +
  resources + theme_bench(group_header_fill = RColorBrewer::brewer.pal(9, "Greens")[3]))--",
  "bench_group@header_fill")
recipe("Visual channels and scales", "Group colour palette",
  "palette accepts an RColorBrewer name or at least two explicit colours in increasing numeric order. Named sequential Brewer palettes run dark to pale; Teals is an alias for BuGn.",
  r"--(q <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
    bounds = quality_bounds, palette = "Purples") + resources)--",
  "bench_group@palette")
recipe("Visual channels and scales", "Fill channel",
  "fill maps raw, normalized or rank values independently of circle area. score is an alias for raw. Raw fill domains pool compatible metrics within a group; use separate groups for different raw units.",
  r"--(plots <- lapply(c("raw", "normalized", "rank"), function(channel) {
  benchplot(d, "Method") +
    bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
      bounds = quality_bounds, fill = channel) + resources
}))--",
  "bench_group@fill", panels = 'setNames(plots, c("Raw fill", "Normalized fill", "Rank fill"))')
recipe("Visual channels and scales", "Bubble area channel",
  "size maps circle area to raw, normalized or rank values. score means raw. Raw areas require non-negative observations and a zero baseline. Mapping rank to area makes larger rank numbers larger, so normalized score is usually easier to read.",
  r"--(q <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
    bounds = quality_bounds, size = "rank") + resources)--",
  "bench_group@size")
recipe("Visual channels and scales", "Bar length channel",
  "length_by can be normalized, raw or rank; score means raw. Raw length preserves a zero baseline and measured units. This example gives time its own group, avoiding a common length scale for seconds and megabytes.",
  r"--(q <- benchplot(d, "Method") + accuracy +
  bench_group("Runtime", "Time", bench_geom_bar(labels = TRUE),
    length_by = "raw", direction = "minimize", palette = "Oranges"))--",
  "bench_group@length_by")
recipe("Visual channels and scales", "Override a fill palette",
  "bench_scale_fill() targets a declared group by name and can override its palette. Explicit colours keep their supplied order; this example selects three Brewer swatches.",
  r"--(q <- p + bench_scale_fill("Accuracy",
  palette = RColorBrewer::brewer.pal(9, "Purples")[c(9, 5, 2)]))--",
  c("bench_scale_fill@group", "bench_scale_fill@palette"))
recipe("Visual channels and scales", "Reverse a palette",
  "reverse flips the final palette without changing raw, normalized or rank values.",
  'q <- p + bench_scale_fill("Accuracy", reverse = TRUE)', "bench_scale_fill@reverse")
recipe("Visual channels and scales", "Select a Brewer range",
  "palette_range selects inclusive swatch indices in the original named Brewer palette. The normal dark-to-pale ordering is applied after selection; reverse can then flip it.",
  'q <- p + bench_scale_fill("Accuracy", palette_range = c(3, 7))', "bench_scale_fill@palette_range")
recipe("Visual channels and scales", "Continuous or discrete colour mapping",
  "discrete samples the nearest palette swatch; continuous interpolates. An explicit choice also sets the key style. Rank colour keys remain discrete ranks. The untouched default retains its existing sampled marks and palette ramp.",
  r"--(r <- p + bench_scale_fill("Accuracy", palette_range = c(3, 7), mapping = "discrete")
q <- p + bench_scale_fill("Accuracy", palette_range = c(3, 7), mapping = "continuous"))--",
  "bench_scale_fill@mapping", panels = 'list("Explicit discrete mapping" = r, "Explicit continuous mapping" = q)')
recipe("Visual channels and scales", "Fill scale limits",
  "limits sets the reference domain and must cover every observed mapped value. Values are validated rather than silently clipped. The fixed raw score domain below reduces exaggeration from a narrow observed range.",
  r"--(r <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
    fill = "raw", bounds = quality_bounds) + resources
q <- r + bench_scale_fill("Accuracy", limits = c(0, 1)))--",
  "bench_scale_fill@limits", panels = 'list("Observed raw domain" = r, "Fixed raw domain [0, 1]" = q)')
recipe("Visual channels and scales", "Bubble area limits",
  "Set a common area reference with limits. The larger domain below reduces circle area without changing any scores. Raw area limits must start at zero.",
  'q <- p + bench_scale_size("Accuracy", limits = c(0, 2))',
  c("bench_scale_size@group", "bench_scale_size@limits"))
recipe("Visual channels and scales", "Bar length limits",
  "A shared reference limit makes bars comparable across benchmark runs. Raw length limits start at zero and must cover all endpoints.",
  r"--(r <- benchplot(d, "Method") + accuracy +
  bench_group("Runtime", "Time", bench_geom_bar(labels = TRUE),
    length_by = "raw", direction = "minimize", palette = "Oranges")
q <- r + bench_scale_length("Runtime", limits = c(0, 100)))--",
  c("bench_scale_length@group", "bench_scale_length@limits"),
  panels = 'list("Observed maximum 70 s" = r, "Reference maximum 100 s" = q)')
recipe("Visual channels and scales", "Incremental scale edits and reset",
  "A title-only scale edit preserves palette, reversal, swatch range, mapping, limits and breaks. The same rule applies to size and length scales. Explicit NULL clears optional overrides. reset = TRUE restores that channel's constructor defaults; the group's original palette and data remain intact.",
  r"--(r <- p + bench_scale_fill("Accuracy", palette = "Purples", reverse = TRUE,
  palette_range = c(2, 7), mapping = "continuous")
q <- r + bench_scale_fill("Accuracy", title = "Accuracy utility")
s <- q + bench_scale_fill("Accuracy", reset = TRUE) +
  bench_scale_size("Accuracy", reset = TRUE) +
  bench_scale_length("Resources", reset = TRUE))--",
  c("bench_scale_fill@reset", "bench_scale_size@reset", "bench_scale_length@reset"),
  panels = 'list("Title edit keeps the mapping" = q, "Explicit scale reset" = s)')
recipe("Visual channels and scales", "Fill guide title and breaks",
  "Customize the fill key with title and increasing breaks within its domain. This changes the guide labels while preserving the mapping.",
  'q <- p + bench_scale_fill("Accuracy", title = "Accuracy score", breaks = c(0, .5, 1))',
  c("bench_scale_fill@title", "bench_scale_fill@breaks"))
recipe("Visual channels and scales", "Size guide title and breaks",
  "Choose representative area values for the size key. Circle area remains proportional to the mapped value.",
  'q <- p + bench_scale_size("Accuracy", title = "Score / area", breaks = c(0, .25, 1))',
  c("bench_scale_size@title", "bench_scale_size@breaks"))
recipe("Visual channels and scales", "Length guide title and breaks",
  "A redundant length key is normally suppressed when fill carries the same mapping. show = TRUE exposes a separate length key with custom ticks and title.",
  'q <- p + bench_scale_length("Resources", show = TRUE, title = "Efficiency / length", breaks = c(0, .5, 1))',
  c("bench_scale_length@title", "bench_scale_length@breaks"))
recipe("Visual channels and scales", "Individual guide visibility",
  "Each scale's show flag controls its own key. Here the resource fill key and bubble size key are hidden, while a separate resource length key is shown.",
  r"--(q <- p + bench_scale_fill("Resources", show = FALSE) +
  bench_scale_size("Accuracy", show = FALSE) +
  bench_scale_length("Resources", show = TRUE))--",
  c("bench_scale_fill@show", "bench_scale_size@show", "bench_scale_length@show"))
recipe("Visual channels and scales", "Broken bar length scale",
  "omit removes an open interval from a group's bar length axis. Use raw units when length_by = raw. It must be strictly inside the length domain and contain no observed endpoints or guide breaks. Crossing bars receive double slashes, and the column names the omitted interval. Fill, scores and printed values stay intact.",
  r"--(r <- benchplot(d, "Method") + accuracy +
  bench_group("Runtime", "Time", bench_geom_bar(labels = TRUE),
    length_by = "raw", direction = "minimize", palette = "Oranges")
q <- r + bench_scale_length("Runtime", omit = c(20, 35), show = TRUE))--",
  "bench_scale_length@omit", panels = 'list("Full raw axis" = r, "Omitted interval 20-35 s" = q)')

recipe("Metadata and icons", "Metadata columns",
  "bench_annotation() inserts input columns before the metrics, in declaration order. Identifiers must be unique; repeated method families belong in metadata.",
  r"--(q <- benchplot(d, "Method") + bench_annotation(c("Stage", "Language")) +
  accuracy + resources)--",
  "bench_annotation@columns")
recipe("Metadata and icons", "Category text colours",
  "Named colours match original strings exactly. Unmatched strings retain normal ink. Use separate annotation calls when columns need different mappings; the same facility works in text metric cells.",
  r"--(r <- benchplot(d, "Method") + bench_annotation("Stage") + accuracy + resources +
  bench_group("Stage", "Stage", bench_geom_text())
colours <- c("One Stage" = RColorBrewer::brewer.pal(9, "Greens")[7])
q <- benchplot(d, "Method") + bench_annotation("Stage", colours = colours) +
  accuracy + resources +
  bench_group("Stage", "Stage", bench_geom_text(colours = colours)))--",
  c("bench_annotation@colours", "bench_geom_text@colours"),
  panels = 'list("Ordinary text" = r, "Matched category colours" = q)')
recipe("Metadata and icons", "Binary plus and minus signs",
  "binary converts logicals, yes/no, 1/0 or existing signs to plus/minus. Matching is case-insensitive; missing inputs keep the normal missing marker.",
  r"--(r <- benchplot(d, "Method") + bench_annotation("GPU") + accuracy + resources +
  bench_group("GPU support", "GPU", bench_geom_text())
q <- benchplot(d, "Method") + bench_annotation("GPU", binary = TRUE) +
  accuracy + resources + bench_group("GPU support", "GPU", bench_geom_text(binary = TRUE)))--",
  c("bench_annotation@binary", "bench_geom_text@binary"),
  panels = 'list("Logical text" = r, "Plus and minus signs" = q)')
recipe("Metadata and icons", "Local icon files",
  "A named path mapping replaces matching annotation values and metric glyphs. PNG and SVG support transparency; JPEG does not. Here Python uses PNG, Bash uses SVG, and R uses a JPEG copy with a white background. Unmatched annotation values stay text; a missing metric mapping raises an error.",
  r"--(paths <- bench_icon(c("Python", "Bash", "R"))
paths["Bash"] <- bench_icon("Bash", format = "svg")
pixels <- png::readPNG(paths["R"])
alpha <- array(rep(pixels[, , 4], 3), dim(pixels[, , 1:3]))
rgb <- pixels[, , 1:3] * alpha + (1 - alpha)
jpeg_path <- tempfile(fileext = ".jpg")
jpeg::writeJPEG(rgb, jpeg_path, quality = 1)
paths["R"] <- jpeg_path
r <- benchplot(d, "Method") + bench_annotation("Language") + accuracy + resources
q <- benchplot(d, "Method") + bench_annotation("Language", icons = paths) +
  accuracy + resources)--",
  "bench_annotation@icons", panels = 'list("Text annotation" = r, "Local PNG, SVG and JPEG files" = q)')
recipe("Metadata and icons", "Paths stored in the data",
  "icons = TRUE reads annotation paths directly. bench_geom_icon() with no mapping does the same for a metric column. Aspect ratios are preserved and repeated files are cached while building a figure.",
  r"--(paths <- bench_icon(c("Python", "Bash", "R"))
z <- d
z$Icon <- unname(paths[z$Language])
q <- benchplot(z, "Method") + bench_annotation("Icon", icons = TRUE) +
  accuracy + resources + bench_group("Implementation", "Icon", bench_geom_icon()))--",
  "bench_geom_icon@paths")
recipe("Metadata and icons", "Built-in language logos",
  "bench_icon() supplies offline mappings and accepts case-insensitive names and aliases. Name the input to match data labels such as Python 3. bench_icons() lists all fourteen logos and credits. The default PNG is transparent and 1024 pixels; SVG sources are available but the renderer embeds both formats as raster images.",
  r"--(icons <- bench_icon(c("Python", "Bash", "R"), format = "png")
bench_icons()[, c("name", "label", "license")]
r <- benchplot(d, "Method") + accuracy + resources +
  bench_group("Language", "Language", bench_geom_text())
q <- benchplot(d, "Method") + accuracy + resources +
  bench_group("Language", "Language", bench_geom_icon(icons)))--",
  c("bench_icon@name", "bench_icon@format", "bench_icons@"),
  panels = 'list("Text metric" = r, "Built-in logos" = q)')

recipe("Legends", "Legend placement",
  "Choose bottom (default), top or right. The complete table moves below top keys; right keys stack beside the body.",
  r"--(q <- p + bench_legend(position = "top")
r <- p + bench_legend(position = "right"))--",
  "bench_legend@position", panels = 'list("Bottom" = p, "Top" = q, "Right" = r)')
recipe("Legends", "Combined symbol guide titles",
  "Rename joint symbol guides with titles, a named character vector keyed by group. This preserves one Worse-to-Better guide per group and leaves the colour and area mappings unchanged. Additional named titles preserve earlier ones; titles = NULL clears all title overrides. Individual-channel titles intentionally produce separate guides.",
  r"--(q <- section_plot + bench_legend(titles = c(Accuracy = "Accuracy utility")))--",
  "bench_legend@titles", panels = 'list("Default joint guide" = section_plot, "Renamed joint guide" = q)')
recipe("Legends", "Separate symbol guides",
  "Independent channels keep separate keys. Automatic normalized symbol-area keys use three labelled marks; joint keys retain six progression marks. Both measure actual glyph widths to keep marks apart, including when custom breaks request more marks.",
  r"--(q <- section_plot + bench_scale_fill("Accuracy", title = "Accuracy utility"))--",
  "bench_scale_fill@title", panels = 'list("Joint guide" = section_plot, "Independent channel title" = q)')
recipe("Legends", "Incremental legend edits and reset",
  "Changing legend position preserves visibility, column count, merging and titles. reset = TRUE restores bottom placement and the other constructor defaults.",
  r"--(r <- p + bench_legend(position = "right", ncol = 1)
q <- r + bench_legend(position = "top")
s <- q + bench_legend(reset = TRUE))--",
  "bench_legend@reset", panels = 'list("Move; keep one column" = q, "Reset legend settings" = s)')
recipe("Legends", "Hide all legends", "show = FALSE removes the guide block. Individual keys can instead be controlled through their scale.",
  'q <- p + bench_legend(show = FALSE)', "bench_legend@show")
recipe("Legends", "Legend column count",
  "ncol is the maximum keys per row. Keys wrap earlier when their labels need more width. The default is eight.",
  'q <- p + bench_legend(ncol = 1)', "bench_legend@ncol")
recipe("Legends", "Merge identical guides",
  "merge combines fully identical keys with equal titles, breaks and mappings. Different palettes or domains remain independent.",
  r"--(r <- benchplot(d, "Method") +
  bench_group("First", c("AUROC", "F1"), bounds = quality_bounds[c("AUROC", "F1")]) +
  bench_group("Second", c("Precision", "Recall"), bounds = quality_bounds[c("Precision", "Recall")]) +
  bench_scale_fill("First", title = "Accuracy") +
  bench_scale_fill("Second", title = "Accuracy")
q <- r + bench_legend(merge = FALSE))--",
  "bench_legend@merge", panels = 'list("Merged identical keys" = r, "Separate keys" = q)')

recipe("Export", "PDF SVG and PNG files",
  "bench_save() chooses the device from filename. PDF/SVG keep text and shapes as vector primitives; SVG uses svglite when installed and may otherwise outline text. Icons remain raster images. The figure below is the actual saved PNG from the same specification.",
  r"--(stem <- tempfile("benchplot-")
bench_save(p, paste0(stem, ".pdf"))
bench_save(p, paste0(stem, ".svg"))
bench_save(p, paste0(stem, ".png"))
layout <- bench_grob(p)$layout_spec)--",
  c("bench_save@plot", "bench_save@filename"),
  panels = 'list("Saved PNG; PDF and SVG also written" = saved_panel(paste0(stem, ".png"), layout$w / 25.4, layout$h / 25.4))')
recipe("Export", "Export width and height",
  "Dimensions are in inches. Supplying one dimension preserves the aspect ratio; specifying both fits the whole figure inside the page. Resizing scales text and marks together. The previews below use the actual exported files at their relative page sizes.",
  r"--(small <- tempfile(fileext = ".png")
wide <- tempfile(fileext = ".png")
bench_save(p, small, width = 3)
bench_save(p, wide, width = 5, height = 2)
layout <- bench_grob(p)$layout_spec)--",
  c("bench_save@width", "bench_save@height"),
  panels = 'list("Width 3 in; automatic height" = saved_panel(small, 3, 3 * layout$h / layout$w), "Page 5 x 2 in" = saved_panel(wide, 5, 2))')
recipe("Export", "Raster resolution",
  "dpi changes PNG pixel resolution while the physical page size remains fixed. It has no effect on vector PDF/SVG. Both actual exports below are shown at the same physical width.",
  r"--(low <- tempfile(fileext = ".png")
high <- tempfile(fileext = ".png")
bench_save(p, low, width = 4, dpi = 96)
bench_save(p, high, width = 4, dpi = 600)
layout <- bench_grob(p)$layout_spec)--",
  "bench_save@dpi",
  panels = 'list("96 dpi" = saved_panel(low, 4, 4 * layout$h / layout$w), "600 dpi" = saved_panel(high, 4, 4 * layout$h / layout$w))')
