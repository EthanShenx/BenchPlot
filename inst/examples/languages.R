library(BenchPlot)

# Synthetic measurements illustrate language annotations, not language performance.
language_data <- data.frame(
  Method = c("Method A", "Method B", "Method C", "Method D"),
  Language = c("Python", "Bash", "R", "Lua"),
  Accuracy = c(.93, .86, .91, .94), Time = c(21, 9, 13, 17)
)
language_icons <- bench_icon(unique(language_data$Language))
languages <- benchplot(language_data, "Method") +
  bench_annotation("Language", icons = language_icons) +
  bench_group("Quality", "Accuracy", bounds = list(Accuracy = c(0, 1)), palette = "Blues") +
  bench_group("Runtime", "Time", "bar", direction = "minimize",
              labels = "Time (s)", palette = "Oranges")
