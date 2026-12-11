library(BenchPlot)

benchmark_dotgrid <- local({
  d <- data.frame(
    Method = c("Graph fit", "Hybrid fit", "Consensus", "Nearest match", "Baseline"),
    Homogeneity = c(.842, .825, .739, .731, .589),
    MutualInformation = c(.723, .705, .581, .592, .455),
    VMeasure = c(.812, .767, .686, .678, .647),
    AMI = c(.716, .679, .583, .580, .561),
    NMI = c(.819, .778, .694, .685, .660),
    ARI = c(.662, .624, .501, .547, .594)
  )
  metrics <- names(d)[-1L]
  d$Overall <- rowSums(d[metrics])
  benchplot(d, "Method") + bench_layout("dotgrid") +
    bench_group("Agreement", metrics,
      labels = c("Homogeneity", "Mutual information", "V-measure", "AMI", "NMI", "ARI")) +
    bench_group("Overall", "Overall", bench_geom_bar(labels = TRUE, label_position = "inside"),
      length_by = "raw", labels = "Overall\nscore") +
    bench_legend(show = FALSE)
})
