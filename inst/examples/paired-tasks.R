library(BenchPlot)

# Synthetic classification benchmark across two test distributions.
paired_data <- data.frame(
  Method = c("Centroid", "Linear SVM", "Ridge logistic", "Single tree",
             "Random forest", "Boosted trees", "Kernel SVM"),
  Features = c("Reduced", "Reduced", "All", "Reduced", "All", "All", "All"),
  Training = c("One stage", "One stage", "One stage", "One stage",
               "Bagging", "Boosting", "One stage"),
  AUC_A = c(.706, .821, .853, .793, .925, .948, .917),
  Sens_A = c(.115, .362, .514, .267, .786, .838, .752),
  Spec_A = c(.995, .974, .969, .941, .936, .952, .961),
  F1_A = c(.195, .483, .624, .351, .815, .862, .802),
  AUC_B = c(.628, .732, .798, .710, .879, .912, .863),
  Sens_B = c(.042, .174, .310, .130, .608, .726, .587),
  Spec_B = c(.988, .963, .945, .915, .933, .937, .949),
  F1_B = c(.072, .234, .371, .171, .637, .724, .631)
)
metrics <- c("AUROC", "Sensitivity", "Specificity", "F1 score")
a <- c("AUC_A", "Sens_A", "Spec_A", "F1_A")
b <- c("AUC_B", "Sens_B", "Spec_B", "F1_B")
# Summary bars span the observed range of the mean scores across methods.
# Detail circles use the fixed score range from zero to one.
paired_data$Summary_A <- rowMeans(paired_data[a])
paired_data$Summary_B <- rowMeans(paired_data[b])
paired_data$Overall <- (paired_data$Summary_A + paired_data$Summary_B) / 2
detail_group <- function(name, summary, cols, palette, header_fill) {
  bench_group(name, c(summary, cols),
              geom = c(list(bench_geom_bar()), rep(list(bench_geom_bubble(decimals = 3)), 4)),
              labels = c(paste(name, "score", sep = "\n"), metrics),
              bounds = stats::setNames(rep(list(c(0, 1)), 4), cols),
              palette = palette, header_fill = header_fill)
}
paired_tasks <- benchplot(paired_data, "Method") + bench_annotation(c("Features", "Training")) +
  bench_group("Overall", "Overall", "bar", labels = "Overall\nscore", palette = "Blues",
              header_fill = RColorBrewer::brewer.pal(9, "Blues")[4]) +
  detail_group("In-domain", "Summary_A", a, RColorBrewer::brewer.pal(9, "Reds")[8:1],
               RColorBrewer::brewer.pal(9, "Reds")[2]) +
  detail_group("Shifted", "Summary_B", b, RColorBrewer::brewer.pal(9, "YlOrBr")[5:1],
               RColorBrewer::brewer.pal(9, "YlOrBr")[1])
