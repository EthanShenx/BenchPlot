library(BenchPlot)

# All data are synthetic. Language logos identify the example implementations.
showcase_plots <- local({
  brewer <- function(name, n = 5L) RColorBrewer::brewer.pal(n, name)
  teal <- brewer("BuGn")
  amber <- brewer("YlOrBr")
  plum <- brewer("Purples")
  ocean <- brewer("Blues")
  mint <- brewer("GnBu")
  rose <- brewer("RdPu")
  iris <- brewer("BuPu")
  grey <- brewer("Greys", 9L)[2L]
  paper <- function(stripe = FALSE, ...) {
    theme_bench(background = "white", ink = "black", line = "black", stripe = stripe,
      stripe_fill = grey, ...)
  }
  unit_bounds <- function(metrics) stats::setNames(rep(list(c(0, 1)), length(metrics)), metrics)
  logos <- function(x) bench_icon(unique(x[!is.na(x)]))

  # Benchmark table 1. The audit reranker's long runtime uses the same broken
  # length axis as every other method. Memory has its own raw unit scale.
  search <- data.frame(
    Method = c("Graph + rerank", "Graph index", "Quantized index", "Coarse index", "Flat scan", "Audit reranker"),
    Language = c("Python", "C++", "Rust", "Go", "R", "Java"),
    GPU = c(TRUE, FALSE, FALSE, FALSE, TRUE, NA),
    Recall = c(.98, .94, .90, .83, .97, .99), NDCG = c(.94, .88, .81, .72, .89, .97),
    Milliseconds = c(17, 8, 4, 3, 20, 188), Memory = c(540, 490, 210, 150, 620, 680)
  )
  search$Utility <- bench_aggregate(search, c("Recall", "NDCG", "Memory"), weights = c(4, 3, 1),
    direction = c("maximize", "maximize", "minimize"), bounds = c(unit_bounds(c("Recall", "NDCG")), list(Memory = c(0, 750))))
  search_table <- benchplot(search, "Method", order_by = "Utility", decreasing = TRUE) +
    bench_annotation("Language", icons = logos(search$Language)) + bench_annotation("GPU", binary = TRUE) +
    bench_group("Weighted utility", "Utility", bench_geom_bar(labels = TRUE, label_position = "inside"),
      bounds = unit_bounds("Utility"), palette = teal, header_fill = teal[2L], decimals = 2) +
    bench_group("Retrieval", c("Recall", "NDCG"), bench_geom_bubble(), parent = "Query benchmark",
      fill = "rank", size = "raw", bounds = unit_bounds(c("Recall", "NDCG")), palette = rev(ocean),
      labels = c("Recall @ 10", "NDCG @ 10"), header_fill = ocean[2L], decimals = 2) +
    bench_scale_size("Retrieval", limits = c(0, 1), breaks = c(0, .5, 1), title = "Score / area") +
    bench_scale_fill("Retrieval", breaks = c(1, 3, 6), title = "Metric rank") +
    bench_group("Latency", "Milliseconds", bench_geom_bar(labels = TRUE), parent = "Query benchmark",
      direction = "minimize", length_by = "raw", palette = amber, header_fill = amber[2L], labels = "Latency (ms)") +
    bench_scale_length("Latency", omit = c(20, 165), show = FALSE) + bench_scale_fill("Latency", show = FALSE) +
    bench_group("Memory", "Memory", bench_geom_bar(labels = TRUE), parent = "Query benchmark",
      direction = "minimize", length_by = "raw", palette = plum, header_fill = plum[2L], labels = "Peak MB") +
    bench_scale_fill("Memory", show = FALSE) + bench_scale_length("Memory", show = FALSE) +
    bench_scale_fill("Weighted utility", show = FALSE) +
    paper(stripe = TRUE, border = TRUE,
      method_header_fill = ocean[2L], parent_header_fill = ocean[1L], header_radius = 3,
      row_height = 6.4, cell_width = 15, label_angle = 43, na_label = "\u00d7")

  # Benchmark table 2. A custom grid cell connects three synthetic forecast
  # errors on a fixed 0--20 range. Each sparkline is keyed by method ID.
  forecast <- data.frame(
    Method = c("Seasonal naive", "ETS", "ARIMA", "Boosted lag", "Temporal net", "Blend"),
    Calibration = c("None", "Analytic", "Analytic", "Conformal", "Conformal", "Conformal"),
    MAPE = c(14.8, 12.2, 11.9, 9.8, 10.6, 9.4), Coverage = c(.71, .84, .88, .91, NA, .93),
    Fit = c(.2, 1.4, 2.7, 11.3, 28.4, 15.8)
  )
  errors <- stats::setNames(list(c(8, 13, 17), c(7, 10, 14), c(6, 11, 15),
    c(5, 8, 11), c(4, 7, 14), c(5, 7, 10)), forecast$Method)
  forecast$Trend <- vapply(errors, mean, numeric(1))
  horizon_dot <- brewer("Reds", 9L)[6L]
  sparkline <- bench_geom_custom(function(cell) {
    value <- errors[[cell$method]] / 20
    x <- grid::unit(c(.16, .5, .84), "npc")
    y <- grid::unit(.14 + .72 * value, "npc")
    grid::grobTree(grid::linesGrob(x, y, gp = grid::gpar(col = "black", lwd = 1.5)),
      grid::pointsGrob(x, y, pch = 21, size = grid::unit(1.45, "mm"),
        gp = grid::gpar(col = NA, fill = horizon_dot)))
  })
  forecast_table <- benchplot(forecast, "Method", order_by = "MAPE") +
    bench_group("Forecast error", c("MAPE", "Trend"),
      list(bench_geom_bar(labels = TRUE), sparkline), direction = "minimize",
      length_by = "raw", palette = mint, labels = c("MAPE (%)", "Horizon profile"), decimals = c(MAPE = 1)) +
    bench_group("Error rank", "MAPE", "rank", direction = "minimize", labels = "Rank") +
    bench_group("Uncertainty", c("Coverage", "Calibration"),
      list(bench_geom_heatmap(), bench_geom_text()),
      fill = "raw", palette = rose, labels = c("90%\ncoverage", "Calibration")) +
    bench_scale_fill("Uncertainty", limits = c(.65, 1), title = "Coverage", breaks = c(.7, .85, 1), mapping = "continuous") +
    bench_group("Training cost", "Fit", bench_geom_bar(labels = TRUE),
      direction = "minimize", length_by = "raw", palette = rose, labels = "Fit (s)", decimals = 1) +
    bench_scale_length("Forecast error", show = FALSE) + bench_scale_fill("Forecast error", show = FALSE) +
    bench_scale_length("Training cost", show = FALSE) + bench_scale_fill("Training cost", show = FALSE) +
    bench_legend(position = "right") +
    paper(stripe = TRUE, border = TRUE,
      method_header_fill = ocean[5L], header_style = "dark", header_radius = 0, label_angle = 0,
      row_height = 6.9, cell_width = 17, na_label = "\u00d7")

  # Criterion matrices. The first has nested strip tracks and exact scores;
  # the second uses bars with shared budget bounds and logos as metric cells.
  developer <- data.frame(Method = c("Bramble", "Cinder", "Kite", "Mica", "Orbit", "Vela"),
    Language = c("Ruby", "TypeScript", "Go", "Rust", "Python", "R"),
    Quickstart = c(.9, .8, .9, .6, 1, .7), Docs = c(.7, 1, .8, .8, .9, .6),
    Examples = c(.65, .85, .8, .65, 1, .9), Tests = c(.7, .9, .8, 1, .85, .75),
    CI = c(.65, .95, .75, 1, .9, .6), License = c(FALSE, TRUE, TRUE, TRUE, TRUE, NA),
    Repro = c(.7, .8, .75, .95, .82, .9))
  learning <- c("Quickstart", "Docs", "Examples")
  assurance <- c("Tests", "CI", "Repro")
  developer$Overall <- rowMeans(developer[c(learning, assurance)])
  audit_matrix <- benchplot(developer, "Method", order_by = "Overall", decreasing = TRUE) +
    bench_annotation("Language", icons = logos(developer$Language)) +
    bench_group("Learning", learning, bench_geom_square(labels = TRUE, decimals = 2),
      parent = "Experience", palette = teal, bounds = unit_bounds(learning), fill = "raw", size = "raw",
      labels = c("Quickstart", "Reference docs", "Examples")) +
    bench_group("Assurance", assurance, "square", parent = "Experience", palette = teal,
      bounds = unit_bounds(assurance), fill = "raw", size = "raw", labels = c("Test coverage", "CI checks", "Reproducibility")) +
    bench_scale_size("Learning", limits = c(0, 1), show = FALSE) + bench_scale_size("Assurance", limits = c(0, 1), show = FALSE) +
    bench_scale_fill("Learning", limits = c(0, 1), title = "Rubric score", mapping = "continuous") +
    bench_scale_fill("Assurance", limits = c(0, 1), title = "Rubric score", mapping = "continuous") +
    bench_group("Policy", "License", bench_geom_text(binary = TRUE), labels = "Open licence") +
    bench_group("Score", "Overall", "heatmap", palette = amber, fill = "raw", labels = "Overall score") +
    bench_scale_fill("Score", limits = c(.6, 1), title = "Overall score", breaks = c(.6, .8, 1), mapping = "continuous") +
    bench_layout("matrix", title = "Rubric", strip_colours = c(Learning = teal[4L], Assurance = ocean[4L],
      Policy = plum[4L], Score = amber[4L])) +
    paper(stripe = TRUE, method_header_fill = teal[2L], parent_header_fill = teal[3L], label_angle = 33,
      cell_width = 14, row_height = 5.2, na_label = "\u00d7")

  edge <- data.frame(Method = c("Tiny CNN", "Mobile ViT", "Distilled", "Pruned", "Int8", "CPU ref"),
    Engine = c("C++", "Python", "Go", "Java", "C", "Fortran"),
    Accuracy = c(.86, .94, .91, .87, .90, .89), Calibration = c(.83, .88, .91, .80, .89, .86),
    Latency = c(8, 29, 14, 12, 7, 42), Footprint = c(19, 41, 27, 21, 12, 38),
    Offline = c(TRUE, FALSE, TRUE, TRUE, TRUE, NA))
  edge$Budget <- bench_aggregate(edge, c("Latency", "Footprint"), direction = "minimize",
    bounds = list(Latency = c(0, 50), Footprint = c(0, 50)))
  edge_matrix <- benchplot(edge, "Method") +
    bench_group("Model quality", c("Accuracy", "Calibration"), "heatmap", palette = iris, fill = "raw") +
    bench_scale_fill("Model quality", limits = c(.75, 1), breaks = c(.75, .85, 1), title = "Holdout score", mapping = "continuous") +
    bench_group("Resources", c("Latency", "Footprint"), bench_geom_bar(labels = TRUE, label_position = "inside"),
      palette = rose, labels = c("Latency (ms)", "Model size (MB)"), direction = "minimize",
      bounds = list(Latency = c(0, 50), Footprint = c(0, 50))) + bench_scale_fill("Resources", show = FALSE) +
    bench_scale_length("Resources", breaks = c(0, .5, 1), title = "Budget headroom") +
    bench_group("Deployment", c("Engine", "Offline"),
      list(bench_geom_icon(logos(edge$Engine)), bench_geom_text(binary = TRUE)), labels = c("Engine", "Offline mode")) +
    bench_group("Budget score", "Budget", "symbol", palette = mint, labels = "Budget score", bounds = unit_bounds("Budget")) +
    bench_legend(titles = c("Budget score" = "Budget utility"), position = "top", ncol = 3) +
    bench_layout("matrix", title = "Edge inference", strip_colours = c("Model quality" = iris[4L], Resources = rose[3L],
      Deployment = ocean[3L], "Budget score" = mint[4L])) +
    paper(method_header_fill = ocean[2L], cell_width = 16, label_angle = 26, row_height = 5.8, na_label = "\u00d7")

  # Sectioned comparisons retain common bounds across datasets while ranks
  # and ordering are calculated independently in each dataset.
  drift <- data.frame(Dataset = rep(c("Clean traffic", "New sources", "Rare classes"), each = 4),
    Method = rep(c("Linear", "Boosted", "Bagged", "Calibrated"), 3),
    Language = rep(c("R", "Python", "C++", "Java"), 3),
    AUROC = c(.93, .97, .96, .95, .88, .93, .91, .94, .78, .88, .83, .89),
    Recall = c(.83, .94, .88, .91, .69, .83, .77, .88, .41, .66, .55, .81),
    ECE = c(.08, .065, .09, .025, .14, .11, .13, .045, .24, .18, .19, .075),
    Runtime = c(6, 15, 19, 17, 7, 16, 22, 18, 8, 18, 24, 21))
  drift$Utility <- bench_aggregate(drift, c("AUROC", "Recall", "ECE"), weights = c(2, 3, 2),
    direction = c("maximize", "maximize", "minimize"), bounds = c(unit_bounds(c("AUROC", "Recall")), list(ECE = c(0, .3))))
  drift_sections <- benchplot(drift, "Method", section = "Dataset", order_by = "Utility", decreasing = TRUE) +
    bench_annotation("Language", icons = logos(drift$Language)) +
    bench_group("Discrimination", c("AUROC", "Recall"), bench_geom_symbol(threshold = .82),
      palette = teal, bounds = list(AUROC = c(.5, 1), Recall = c(0, 1))) +
    bench_group("Calibration", "ECE", bench_geom_symbol(labels = TRUE, decimals = 2), palette = plum,
      bounds = list(ECE = c(0, .3)), direction = "minimize", labels = "Cal. error (lower)") +
    bench_group("Latency", "Runtime", bench_geom_bar(labels = TRUE, label_position = "inside"),
      palette = amber, direction = "minimize", length_by = "raw", labels = "Latency (ms)") +
    bench_scale_fill("Latency", show = FALSE) + bench_scale_length("Latency", show = FALSE) +
    bench_group("Overall", "Utility", bench_geom_symbol(), palette = ocean, bounds = unit_bounds("Utility"), labels = "Utility") +
    bench_layout("sectioned", section_fill = teal[2L], title = "Classifier") +
    bench_legend(position = "right", titles = c(Discrimination = "Discrimination", Calibration = "Calibration utility", Overall = "Weighted utility")) +
    paper(stripe = TRUE, method_header_fill = teal[2L], header_radius = .8, row_height = 5, cell_width = 12, label_angle = 24)

  solvers <- data.frame(Dataset = rep(c("10k variables", "1M variables"), each = 5),
    Method = rep(c("Proximal", "Trust region", "L-BFGS", "Coordinate", "Newton"), 2),
    Memory = c(38, 81, 46, 25, 115, 210, 680, 260, 190, NA),
    Residual = c(.027, .008, .015, .035, .004, .044, .016, .021, .058, NA),
    Success = c(.96, .99, .98, .92, 1, .91, .93, .95, .83, 0),
    Steps = c(81, 27, 50, 122, 11, 122, 57, 95, 183, NA),
    State = c(rep("Converged", 5), "Converged", "Converged", "Converged", "Stalled", "OOM"))
  solver_sections <- benchplot(solvers, "Method", section = "Dataset", order_by = "Success", decreasing = TRUE) +
    bench_group("Reliability", "Success", bench_geom_symbol(labels = TRUE, decimals = 2),
      palette = iris, bounds = unit_bounds("Success"), labels = "Success\nrate") +
    bench_group("Precision", "Residual", bench_geom_symbol(threshold = .65), fill = "rank", size = "normalized",
      palette = rev(rose), direction = "minimize", bounds = list(Residual = c(0, .065)), labels = "Residual\n(lower)") +
    bench_scale_fill("Precision", title = "Residual rank", breaks = c(1, 3, 5)) +
    bench_scale_size("Precision", title = "Residual utility", breaks = c(0, .5, 1)) +
    bench_group("Cost", c("Memory", "Steps"), "heatmap", palette = rose, direction = "minimize",
      bounds = list(Memory = c(0, 750), Steps = c(0, 200)), labels = c("Memory\nefficiency", "Step\nefficiency")) +
    bench_scale_fill("Cost", show = FALSE) +
    bench_group("Outcome", "State", bench_geom_text()) +
    bench_layout("sectioned", section_fill = plum[2L], title = "Solver") +
    bench_legend(position = "bottom", ncol = 3, titles = c(Reliability = "Success rate")) +
    paper(method_header_fill = plum[2L], header_radius = 3, cell_width = 14, row_height = 5.8,
      label_angle = 0, na_label = "\u00d7")

  # Quantile-spaced runs give reproducible samples for distribution examples.
  run_sample <- function(centre, spread, n = 21L) {
    Map(function(m, s) round(m + s * stats::qnorm(stats::ppoints(n)), 3), centre, spread)
  }

  builds <- data.frame(Method = c("Reference", "Shared cache", "Remote cache", "Split jobs", "Warm pool"),
    Language = c("Java", "Rust", "Go", "C++", "TypeScript"))
  builds$Cold <- run_sample(c(92, 86, 75, 60, 72), c(11, 10, 13, 8, 9), 9L)
  builds$Warm <- run_sample(c(75, 37, 26, 45, 22), c(8, 7, 5, 6, 4), 9L)
  builds$Saved <- Map(function(cold, warm, shift) {
    paired <- (seq_along(warm) + shift - 1L) %% length(warm) + 1L
    round(cold - warm[paired], 2)
  }, builds$Cold, builds$Warm, c(2L, 3L, 2L, 4L, 3L))
  builds$Rank <- bench_rank(vapply(builds$Warm, stats::median, numeric(1)), direction = "minimize")
  build_colours <- stats::setNames(brewer("Set2"), builds$Method)
  build_boxes <- benchplot(builds, "Method", order_by = "Rank") +
    bench_annotation("Language", icons = logos(builds$Language)) +
    bench_group("Runner time", c("Cold", "Warm"),
      bench_geom_distribution(build_colours, breaks = c(0, 30, 60, 90, 120)), direction = "minimize",
      labels = c("Cold build (s)", "Warm build (s)"), bounds = list(Cold = c(0, 120), Warm = c(0, 120))) +
    bench_group("Cache benefit", "Saved", bench_geom_distribution(build_colours, breaks = c(-20, 0, 25, 50, 75)),
      labels = "Seconds saved", bounds = list(Saved = c(-20, 85))) +
    bench_group("Warm build", "Rank", bench_geom_badge(build_colours, decimals = 0), direction = "minimize", labels = "Rank") +
    bench_layout("boxplot", title = "Build system") +
    paper(stripe = TRUE, group_header_fill = teal[2L], header_radius = 1.2, row_height = 6)

  regression <- data.frame(Method = c("Least squares", "Huber", "Tukey", "Quantile", "RANSAC", "Trimmed"))
  regression$Clean <- run_sample(c(1.23, 1.26, 1.32, 1.42, 1.36, 1.38), c(.13, .12, .12, .14, .18, .13), 9L)
  regression$Corrupt <- run_sample(c(3.66, 1.80, 1.63, 2.06, 1.49, 1.75), c(.58, .19, .15, .26, .28, .17), 9L)
  regression$Corrupt[[5]] <- c(regression$Corrupt[[5]], 4.65, 4.80, NA)
  regression$Corrupt[[6]] <- c(1.60, 1.72, 1.75, 1.81, NA)
  regression$Shift <- vapply(regression$Corrupt, stats::median, numeric(1), na.rm = TRUE) -
    vapply(regression$Clean, stats::median, numeric(1))
  reg_colours <- stats::setNames(brewer("Set3", 6L), regression$Method)
  robust_boxes <- benchplot(regression, "Method", order_by = "Shift") +
    bench_group("Repeated tests", c("Clean", "Corrupt"),
      list(bench_geom_distribution(reg_colours, breaks = seq(.8, 1.8, .2)),
           bench_geom_distribution(reg_colours, breaks = 0:5)), direction = "minimize",
      labels = c("Clean target RMSE", "Corrupted target RMSE"), bounds = list(Clean = c(.8, 1.9), Corrupt = c(0, 5))) +
    bench_group("Median change", "Shift", bench_geom_badge(reg_colours, decimals = 2),
      direction = "minimize", labels = "RMSE increase") +
    bench_layout("boxplot", title = "Estimator") +
    paper(border = TRUE, group_header_fill = plum[2L], header_radius = 1, row_height = 6.4)

  # Ridgeline 1. Colour and area of the summary square use different inputs.
  codecs <- data.frame(Method = c("Swift", "Balanced", "Perceptual", "Lossless", "Archive"),
    Used = c(.55, .40, .32, .72, .27))
  codecs$Encode <- run_sample(c(125, 85, 60, 42, 28), c(12, 13, 7, 6, 4), 32)
  codecs$Decode <- run_sample(c(455, 410, 370, 310, 236), c(24, 20, 26, 21, 18), 32)
  codecs$Fidelity <- run_sample(c(.79, .88, .91, .97, .92), c(.018, .022, .024, .005, .01), 32)
  codec_metrics <- c("Encode", "Decode", "Fidelity")
  trials <- lapply(seq_along(codec_metrics), function(j) {
    runs <- codecs[[codec_metrics[j]]]
    # Shift the run order by method and metric to give the trials distinct ranks.
    aligned <- lapply(seq_along(runs), function(i) {
      sample <- runs[[i]]
      sample[(seq_along(sample) - 1L + i * (4L * j + 3L)) %% length(sample) + 1L]
    })
    apply(do.call(rbind, aligned), 2, bench_rank, ties = "average")
  })
  decision_rank <- Reduce(`+`, trials) / length(trials)
  codecs$MeanRank <- rowMeans(decision_rank)
  codecs$RankSD <- apply(decision_rank, 1, stats::sd)
  codec_ridges <- benchplot(codecs, "Method") +
    bench_group("Encode", "Encode", bench_geom_distribution(breaks = c(0, 50, 100, 150)),
      parent = "Throughput", palette = ocean, bounds = list(Encode = c(0, 155)), labels = "Encode") +
    bench_group("Decode", "Decode", bench_geom_distribution(breaks = c(0, 150, 300, 450)),
      parent = "Throughput", palette = ocean, bounds = list(Decode = c(0, 525)), labels = "Decode") +
    bench_group("Fidelity", "Fidelity", bench_geom_distribution(breaks = c(.7, .8, .9, 1)),
      palette = rose, bounds = list(Fidelity = c(.7, 1)), labels = "Similarity") +
    bench_group("Storage", "Used", "bar", palette = rose, labels = "Size fraction", length_by = "raw", direction = "minimize") +
    bench_group("Ranking", "MeanRank", bench_geom_square(size_column = "RankSD"),
      fill = "raw", size = "raw", palette = rev(teal), direction = "minimize", labels = "Rank") +
    bench_scale_fill("Encode", show = FALSE) + bench_scale_fill("Decode", show = FALSE) + bench_scale_fill("Fidelity", show = FALSE) +
    bench_scale_fill("Storage", show = FALSE) + bench_scale_length("Storage", limits = c(0, 1), breaks = c(0, .25, .5, .75, 1), show = FALSE) +
    bench_scale_fill("Ranking", limits = c(1, 5), breaks = c(1, 3, 5), title = "Mean rank", mapping = "continuous") +
    bench_scale_size("Ranking", limits = c(0, 1), breaks = c(0, .4, .8), title = "Rank SD", reverse = TRUE) +
    bench_layout("ridgeline", title = "Codec") + bench_legend(position = "right") +
    paper(method_header_fill = ocean[2L], parent_header_fill = ocean[2L], group_header_fill = iris[2L],
      header_radius = .7, row_height = 6.2, cell_width = 19, na_label = "\u00d7")

  # Ridgeline 2. Queueing under bursts is deliberately skewed and bimodal.
  queue <- data.frame(Method = c("Direct", "Batch", "Cache", "Async", "Adaptive"),
    Engine = c("Lua", "Go", "Rust", "JavaScript", "C++"),
    Completed = c(0, .93, .97, NA, .99), Retries = c(18, 5, 4, 8, 2))
  queue$Quiet <- run_sample(c(28, 35, 13, 22, 16), c(6, 5, 3, 4, 3), 45)
  gamma_runs <- function(shape, scale) round(stats::qgamma(stats::ppoints(45), shape = shape, scale = scale), 3)
  queue$Busy <- list(gamma_runs(3, 30), gamma_runs(6, 12), c(run_sample(25, 6, 27)[[1]], gamma_runs(7, 8)),
    gamma_runs(3, 21), c(run_sample(22, 4, 30)[[1]], run_sample(86, 10, 15)[[1]]))
  queue$QueueDelta <- list(run_sample(-12, 8)[[1]], run_sample(8, 6)[[1]], run_sample(1, 2)[[1]],
    rep(0, 21), c(run_sample(-8, 4, 15)[[1]], run_sample(15, 3, 7)[[1]]))
  queue_colours <- stats::setNames(rep(plum[3L], nrow(queue)), queue$Method)
  queue_colours["Async"] <- "black" # The constant observation is rendered as a line.
  queue_ridges <- benchplot(queue, "Method") + bench_annotation("Engine", icons = logos(queue$Engine)) +
    bench_group("Quiet", "Quiet", bench_geom_distribution(breaks = c(0, 20, 40, 60)), parent = "Response time (ms)",
      palette = teal, bounds = list(Quiet = c(0, 60)), direction = "minimize", labels = "Quiet") +
    bench_group("Burst", "Busy", bench_geom_distribution(breaks = c(0, 100, 200, 300)), parent = "Response time (ms)",
      palette = teal, bounds = list(Busy = c(0, 300)), direction = "minimize", labels = "Burst") +
    bench_group("Queueing", "QueueDelta", bench_geom_distribution(queue_colours, breaks = c(-30, 0, 30)),
      bounds = list(QueueDelta = c(-30, 30)), direction = "minimize", labels = "Change (ms)") +
    bench_group("Service", "Completed", "bar", palette = amber, length_by = "raw", fill = "raw", labels = "Completed") +
    bench_scale_length("Service", limits = c(0, 1), breaks = c(0, .5, 1), show = FALSE) +
    bench_scale_fill("Service", limits = c(0, 1), show = FALSE) +
    bench_group("Retries", "Retries", bench_geom_badge(decimals = 0), direction = "minimize", palette = ocean) +
    bench_scale_fill("Quiet", show = FALSE) + bench_scale_fill("Burst", show = FALSE) +
    bench_scale_fill("Retries", show = FALSE) + bench_layout("ridgeline", title = "Scheduler") +
    paper(stripe = TRUE, border = TRUE, na_label = "\u00d7", parent_header_fill = teal[2L],
      group_header_fill = amber[2L], header_radius = 3, row_height = 6.5, cell_width = 19)

  # Equal-sized dots keep exact scores easy to read. The first grid has a
  # weighted summary, and the second compares signed deltas on a fixed scale.
  clusters <- data.frame(Method = c("Graph fusion", "Consensus", "Mixture", "Spectral", "Density", "Agglomerative"),
    Language = c("Python", "R", "C++", "Java", "Rust", "Fortran"),
    ARI = c(.87, .83, .73, .81, .58, .63), NMI = c(.88, .85, .76, .86, .67, .68),
    AMI = c(.84, .82, .70, .83, .59, .60), Homogeneity = c(.94, .83, .78, .91, .74, .65),
    Completeness = c(.85, .90, .82, .76, .59, .72), Stability = c(.9, .96, .64, .72, .83, .88))
  cluster_metrics <- names(clusters)[-(1:2)]
  clusters$Utility <- bench_aggregate(clusters, cluster_metrics, weights = c(3, 1, 1, 1, 1, 2), bounds = unit_bounds(cluster_metrics))
  clustering_dots <- benchplot(clusters, "Method", order_by = "Utility", decreasing = TRUE) +
    bench_annotation("Language", icons = logos(clusters$Language)) +
    bench_group("Agreement", cluster_metrics, palette = brewer("PRGn", 7L),
      labels = c("ARI", "NMI", "AMI", "Homogeneity", "Completeness", "Resample stability"), decimals = 2) +
    bench_group("Overall", "Utility", bench_geom_bar(labels = TRUE, label_position = "inside", decimals = 2),
      length_by = "raw", bounds = unit_bounds("Utility"), labels = "Weighted\nutility", palette = teal) +
    bench_scale_length("Overall", limits = c(0, 1), show = FALSE) + bench_scale_fill("Overall", show = FALSE) +
    bench_scale_fill("Agreement", title = "Within-metric utility", breaks = c(0, .5, 1), mapping = "continuous") +
    bench_layout("dotgrid", title = "Method") +
    paper(stripe = TRUE, row_height = 9.8, cell_width = 15, label_angle = -36)

  routes <- data.frame(Method = c("Bidirectional", "Landmarks", "Contraction", "Multi-level", "Flow model", "Heuristic"),
    Peak = c(-13, -16, -21, -11, -18, 7), Rural = c(0, -9, -12, -10, -16, 11),
    Night = c(-4, -3, -13, 6, NA, -8), Rain = c(2, -14, -9, -13, -15, 10),
    Reliability = c(.92, .95, .97, .88, .90, .70), Budget = c(.42, .63, .82, .74, .37, .96))
  travel <- c("Peak", "Rural", "Night", "Rain")
  routes$MeanChange <- rowMeans(routes[travel], na.rm = TRUE)
  route_dots <- benchplot(routes, "Method", order_by = "MeanChange") + bench_layout("dotgrid", title = "Planner") +
    bench_group("Travel", travel, fill = "raw", direction = "minimize", decimals = 0,
      palette = rev(brewer("RdBu", 7L)),
      labels = c("Peak traffic", "Rural roads", "Night traffic", "Heavy rain")) +
    bench_scale_fill("Travel", limits = c(-25, 25), breaks = c(-25, 0, 25), title = "Travel time change (%)", mapping = "continuous") +
    bench_group("Summary", c("Reliability", "Budget"), bench_geom_bar(labels = TRUE, label_position = "inside", decimals = 2),
      bounds = unit_bounds(c("Reliability", "Budget")), length_by = "raw", palette = mint,
      labels = c("On-time\nrate", "Budget\nremaining")) +
    bench_scale_length("Summary", limits = c(0, 1), show = FALSE) + bench_scale_fill("Summary", show = FALSE) +
    bench_legend(position = "top") +
    paper(cell_width = 16, row_height = 9, label_angle = -28, na_label = "\u00d7")

  list(`search-under-load` = search_table, `forecast-horizons` = forecast_table,
    `developer-experience` = audit_matrix, `edge-inference` = edge_matrix,
    `classification-drift` = drift_sections, `solver-scale-up` = solver_sections,
    `build-latency` = build_boxes, `robust-regression` = robust_boxes,
    `image-compression` = codec_ridges, `request-bursts` = queue_ridges,
    `clustering-agreement` = clustering_dots, `route-planning` = route_dots)
})
