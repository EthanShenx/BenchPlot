library(BenchPlot)

# Synthetic numerical optimization benchmark on a fixed workload.
solvers_data <- data.frame(
  Solver = c("Trust region", "L-BFGS", "Coordinate", "Nelder-Mead", "Projected GD", "Newton"),
  Derivatives = c("Second", "First", "First", "None", "First", "Second"),
  Residual = c(.003, .006, .019, .046, .022, .002),
  Success = c(.97, .94, .83, .75, .86, .97),
  Iterations = c(18, 32, 170, 280, 145, 12),
  Seconds = c(1.4, .9, 2.2, 5.3, NA, 1.8)
)
solvers <- benchplot(solvers_data, "Solver", order_by = "Residual") +
  bench_annotation("Derivatives") +
  bench_group("Solution quality", c("Residual", "Success"),
              geom = list(bench_geom_heatmap(), bench_geom_bubble(TRUE)),
              palette = "Oranges", fill = "rank", size = "raw",
              direction = c("minimize", "maximize")) +
  bench_group("Convergence", c("Iterations", "Seconds"),
              geom = list(bench_geom_rank(), bench_geom_text()),
              direction = "minimize", palette = "Greys",
              labels = c("Iterations rank", "Time (s)")) +
  bench_scale_size("Solution quality", limits = c(0, 1), title = "Circle area / success rate") +
  bench_legend(ncol = 2)
