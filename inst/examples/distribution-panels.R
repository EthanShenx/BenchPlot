library(BenchPlot)

panel_examples <- local({
  methods <- c("Nearest match", "Graph match", "Landmark fit", "Elastic fit",
               "Affine fit", "Coarse fit", "Hybrid fit", "Robust fit")
  d <- data.frame(Method = methods)
  folds <- c(-1.25, -.87, -.51, -.16, .05, .19, .23, .35, .62, 1.48)
  observations <- function(centres, spreads, cross = 0) {
    lapply(seq_along(centres), function(i) {
      order <- (seq_along(folds) + i * cross - 1L) %% length(folds) + 1L
      round(centres[i] + spreads[i] * folds[order], 3)
    })
  }
  d$Correlation <- observations(c(.43, .73, .56, .81, .64, .22, .76, .84),
                                c(.16, .13, .22, .11, .12, .17, .15, .08), 2)
  d$Similarity <- observations(c(.52, .68, .71, .91, .59, .27, .84, .90),
                               c(.14, .066, .14, .045, .15, .16, .10, .063), 3)
  d$Agreement <- observations(c(.48, .65, .72, .79, .58, .31, .77, .89),
                              c(.14, .15, .11, .13, .21, .15, .14, .072), 1)
  d$Information <- observations(c(.22, .29, .13, .49, .24, .06, .46, .37),
                                c(.075, .095, .054, .12, .12, 0, .11, .07), 2)
  d$Accuracy <- c(.54, .70, .78, .87, .61, NA, .91, .94)
  d$Inner <- c(.46, .64, .81, .83, .71, NA, .83, .93)
  d$Middle <- c(.51, .71, .73, .88, .60, NA, .79, .91)
  d$Outer <- c(.40, .67, .76, .91, .56, NA, .88, .96)
  metrics <- c("Correlation", "Similarity", "Agreement", "Information")
  metric_labels <- c("Correlation", "Similarity", "Agreement", "Information\ngain")
  metric_ranks <- lapply(d[metrics], function(runs) apply(do.call(rbind, runs), 2, bench_rank))
  fold_ranks <- Reduce(`+`, metric_ranks) / length(metrics)
  d$MeanRank <- rowMeans(fold_ranks)
  d$RankSD <- apply(fold_ranks, 1, stats::sd)
  d$Overall <- bench_rank(d$MeanRank, direction = "minimize")

  method_colours <- stats::setNames(c("#ADCDE2", "#C8B9E0", "#D4B992", "#A5CEC0",
                                     "#F4BAAC", "#D6D894", "#91B6D1", "#E6AAC0"), methods)
  box_bounds <- list(Correlation = c(-.25, 1), Similarity = c(0, 1),
                     Agreement = c(0, 1), Information = c(0, .7))
  boxes <- benchplot(d, "Method") + bench_layout("boxplot", title = "Method") +
    bench_group("Repeated-run scores", metrics,
      list(bench_geom_distribution(method_colours, c(-.25, 0, .5, 1)),
      bench_geom_distribution(method_colours, seq(0, 1, .25)),
      bench_geom_distribution(method_colours, seq(0, 1, .25)),
      bench_geom_distribution(method_colours, c(0, .2, .4, .6))),
      labels = metric_labels, bounds = box_bounds) +
    bench_group("Overall", "Overall", bench_geom_badge(method_colours, decimals = 0),
      labels = "Rank", direction = "minimize")

  bar_cols <- c("Accuracy", "Inner", "Middle", "Outer")
  ridge_palettes <- c("Blues", "Reds", "PuBuGn", "YlOrBr")
  ridge_geom <- bench_geom_distribution(breaks = seq(0, 1, .25))
  ridges <- benchplot(d, "Method") + bench_layout("ridgeline")
  for (i in seq_along(metrics)) {
    metric <- metrics[i]
    group <- gsub("\n", " ", metric_labels[i], fixed = TRUE)
    ridges <- ridges + bench_group(group, metric, ridge_geom,
      labels = metric_labels[i], parent = "Repeated-run scores", palette = ridge_palettes[i],
      bounds = stats::setNames(list(c(0, 1)), metric), fill = "raw") +
      bench_scale_fill(group, limits = c(0, 1), reverse = TRUE, mapping = "continuous", show = FALSE)
  }
  ridges <- ridges +
    bench_group("Holdout scores", bar_cols, "bar", labels = c("Accuracy", "Inner", "Middle", "Outer"),
      length_by = "raw", fill = "raw", palette = "Blues", bounds = stats::setNames(rep(list(c(0, 1)), 4), bar_cols)) +
    bench_scale_length("Holdout scores", limits = c(0, 1), breaks = seq(0, 1, .25), show = FALSE) +
    bench_scale_fill("Holdout scores", limits = c(0, 1), reverse = TRUE, show = FALSE) +
    bench_group("Overall", "MeanRank", bench_geom_square(size_column = "RankSD"), fill = "raw", size = "raw",
      labels = "Rank", direction = "minimize", palette = c("#AE585E", "#EDD3D0", "#A6CCDD", "#254A73")) +
    bench_scale_fill("Overall", limits = c(1, length(methods)), breaks = c(1, 4, 8),
      title = "Mean rank (1 is best)", mapping = "continuous") +
    bench_scale_size("Overall", limits = c(0, 1), breaks = seq(0, .75, .25),
      title = "Rank standard deviation", reverse = TRUE) +
    bench_legend(position = "right") + theme_bench(na_label = "*")
  list(boxplot = boxes, ridgeline = ridges)
})

benchmark_boxplots <- panel_examples$boxplot
benchmark_ridgelines <- panel_examples$ridgeline
