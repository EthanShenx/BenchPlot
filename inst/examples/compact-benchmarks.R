# Two compact benchmark tables using simulated scores.
compact_benchmarks <- function() {
  brewer <- RColorBrewer::brewer.pal
  score_bounds <- function(metrics) stats::setNames(rep(list(c(0, 1)), length(metrics)), metrics)

  batch <- c("Batch mixing", "Connectivity", "Neighbour agreement")
  alignment <- c("Modality agreement", "Label transfer", "Profile correlation")
  conservation <- c("Cluster agreement", "Label F1", "Local purity")
  metrics <- c(batch, alignment, conservation)
  d <- data.frame(Method = c("Aster", "Birch", "Cedar", "Dune", "Elm", "Fir", "Ginkgo"),
                  Scenario = c("Online", "Offline", "Online", "Online",
                               "Offline", "Offline", "Online"))
  for (i in seq_along(metrics)) {
    d[[metrics[i]]] <- ((seq_len(nrow(d)) * (2 + i %% 3) + i * 4) %% 17) / 16
  }
  d$Batch <- rowMeans(d[batch])
  d$Alignment <- rowMeans(d[alignment])
  d$Conservation <- rowMeans(d[conservation])
  d$Overall <- bench_aggregate(d, metrics, bounds = score_bounds(metrics))

  mark_group <- function(name, metrics, summary, palette) {
    columns <- c(metrics, summary)
    bench_group(name, columns,
      geom = c(rep(list(bench_geom_bubble(labels = FALSE)), length(metrics)),
               list(bench_geom_bar(height = .68))),
      fill = "rank", palette = palette, bounds = score_bounds(columns))
  }
  single <- benchplot(d, "Method", order_by = "Overall", decreasing = TRUE) +
    bench_annotation("Scenario") +
    bench_layout("sectioned", section_labels = "none", metadata_headers = TRUE,
                 group_rules = "dashed") +
    mark_group("Batch", batch, "Batch", "Greens") +
    mark_group("Alignment", alignment, "Alignment", "PuRd") +
    mark_group("Conservation", conservation, "Conservation", "Blues") +
    bench_group("Overall", "Overall", bench_geom_bar(height = .68), palette = "Oranges", fill = "rank",
                bounds = score_bounds("Overall")) +
    theme_bench(cell_width = 5.4, row_height = 5, label_angle = 90, fontsize = 8,
                stripe_fill = "#E5E5E5", line = "black") +
    bench_legend(position = "right")
  for (name in c("Batch", "Alignment", "Conservation", "Overall")) {
    single <- single + bench_scale_fill(name, reverse = TRUE, mapping = "discrete")
    if (name != "Overall") single <- single + bench_scale_size(name,
      title = "Score", area_range = c(.045, .92), show = name == "Batch")
    single <- single + bench_scale_length(name, show = FALSE)
  }

  quality <- c("Assigned cells", "Local agreement")
  profile <- c("Marker recall", "Profile agreement", "Feature specificity")
  composition <- c("Cell-type agreement", "Proportion match", "Neighbour purity")
  metrics <- c(quality, profile, composition)
  datasets <- c("Cortex\nSimulation", "Cortex\nAssay", "Lung\nAssay", "Liver\nAssay")
  d <- data.frame(Dataset = rep(datasets, each = 6),
                  Tool = rep(c("Atlas", "Beryl", "Cobalt", "Delta", "Estuary", "Flint"), 4))
  for (i in seq_along(metrics)) {
    d[[metrics[i]]] <- ((seq_len(nrow(d)) * (2 + i %% 5) + i * 3) %% 23) / 22
  }
  d[7:12, "Feature specificity"] <- NA
  d$Overall <- rowMeans(d[metrics], na.rm = TRUE)
  d$Rank <- d$Overall
  ranked <- bench_geom_bubble(labels = FALSE, rank_labels = 3)
  sectioned <- benchplot(d, "Tool", section = "Dataset", order_by = "Overall", decreasing = TRUE) +
    bench_layout("sectioned", title = "Tool", section_labels = "left", metric_labels = "bottom",
                 group_headers = "fill", group_rules = "solid",
                 section_colours = stats::setNames(brewer(4, "Dark2"), datasets)) +
    bench_group("Cell quality", quality, ranked, palette = "Oranges",
                bounds = score_bounds(quality), header_fill = brewer(9, "Oranges")[2]) +
    bench_group("Profile fidelity", profile, ranked, palette = "Purples",
                bounds = score_bounds(profile), header_fill = brewer(9, "Purples")[2]) +
    bench_group("Composition", composition, ranked, palette = "YlOrBr",
                bounds = score_bounds(composition), header_fill = brewer(9, "YlOrBr")[2]) +
    bench_group("Overall", "Overall", bench_geom_bar(height = .52), palette = "Greens",
                bounds = score_bounds("Overall")) +
    bench_group("Rank", "Rank", bench_geom_rank(boxed = TRUE), fill = "rank", palette = "RdYlGn") +
    theme_bench(label_angle = 45, fontsize = 8, cell_width = 8.5, row_height = 4.6,
                stripe_fill = "#F2F2F2", na_label = "-", method_header_fill = "white",
                line = "#B0B0B0") +
    bench_legend(show = FALSE)
  for (name in c("Cell quality", "Profile fidelity", "Composition")) {
    sectioned <- sectioned + bench_scale_size(name, area_range = c(.2, .84)) +
      bench_scale_fill(name, palette_range = c(1, 5))
  }
  list(single = single, sectioned = sectioned)
}
