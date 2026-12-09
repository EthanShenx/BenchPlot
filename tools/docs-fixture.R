library(BenchPlot)

# All documentation measurements are synthetic.
d <- data.frame(
  Method = c("Aster", "Birch", "Cedar", "Dune"),
  AUROC = c(.9127, .8594, .9127, NA), F1 = c(.871, .82, .891, .79),
  Precision = c(.91, .85, .93, .83), Recall = c(.84, .79, .88, .76),
  Time = c(5, 15, 40, 70), Memory = c(120, 180, 240, NA),
  Stage = c("One Stage", "Two Stage", "One Stage", "Two Stage"),
  GPU = c(TRUE, FALSE, TRUE, NA), Language = c("Python", "Bash", "R", NA)
)
quality_bounds <- list(AUROC = c(0, 1), F1 = c(0, 1),
                       Precision = c(0, 1), Recall = c(0, 1))
resource_bounds <- list(Time = c(0, 80), Memory = c(0, 400))
accuracy <- bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
                        palette = "Blues", bounds = quality_bounds)
resources <- bench_group("Resources", c("Time", "Memory"), "bar",
                         direction = "minimize", bounds = resource_bounds,
                         labels = c("Time (s)", "Memory (MB)"), palette = "Oranges")
p <- benchplot(d, "Method") + accuracy + resources
