library(BenchPlot)

# The same synthetic measurements appear in every panel.
d <- data.frame(Method = c("Centroid", "Ridge", "SVM", "Boosting"),
                Device = c("CPU", "CPU", "GPU", NA),
                Accuracy = c(.1264, .4876, .7824, NA),
                F1 = c(.2147, .5379, .8194, .9276),
                Precision = c(.3317, .5912, .8398, .9441),
                Recall = c(.1741, .4871, .7923, .9051),
                Time = c(2, 12, 27, 40))

make_variation <- function(bar = bench_geom_bar(), accuracy = bench_geom_bubble(),
                           decimals = NULL, icons = NULL, icon_metric = FALSE) {
  p <- benchplot(d, "Method") + bench_annotation("Device", icons = icons) +
    bench_group("Accuracy", c("Accuracy", "F1", "Precision", "Recall"), accuracy, palette = "Blues",
                bounds = list(Accuracy = c(0, 1), F1 = c(0, 1), Precision = c(0, 1), Recall = c(0, 1)), decimals = decimals) +
    bench_group("Runtime", "Time", bar, direction = "minimize",
                palette = "Oranges", labels = "Time (s)")
  if (icon_metric) p <- p + bench_group("Hardware", "Device", bench_geom_icon(icons))
  p
}

icon_paths <- c(
  CPU = system.file("examples", "icons", "cpu.svg", package = "BenchPlot", mustWork = TRUE),
  GPU = system.file("examples", "icons", "gpu.svg", package = "BenchPlot", mustWork = TRUE)
)
base <- make_variation()
variations <- list(
  backgrounds = list(
    "Default neutral grey: #D9D9D9" = base,
    "Neutral grey at 80% white: grey(0.8)" = base + theme_bench(stripe_fill = grey(0.8)),
    "Blue-grey: #E5E5E9" = base + theme_bench(stripe_fill = "#E5E5E9"),
    "Blue-grey: #C5CAD7" = base + theme_bench(stripe_fill = "#C5CAD7"),
    "Blue-grey: #96A0B3" = base + theme_bench(stripe_fill = "#96A0B3"),
    "Blue-grey: #6E788D" = base + theme_bench(stripe_fill = "#6E788D")),
  header_colours = list(
    "Default row stripes and headers" = base,
    "Blue-grey row stripes; default headers stay unchanged" =
      base + theme_bench(stripe_fill = "#C5CAD7"),
    "Row stripes, method and metric group headers set independently" =
      base + theme_bench(stripe_fill = "#C5CAD7", method_header_fill = "#252525",
                         group_header_fill = "#C7E9C0")),
  headers = list(
    "Default light headers" = base,
    "Dark headers with white text" = base + theme_bench(header_style = "dark")),
  corners = list(
    "Default capsule headers and square bars" = base,
    "Square headers" = base + theme_bench(header_radius = 0),
    "0.8 mm headers and 0.6 mm bar corners" =
      make_variation(bench_geom_bar(radius = .6)) + theme_bench(header_radius = .8)),
  decimals = list(
    "Default significant digits" = base,
    "Accuracy 3 decimals, F1 1 decimal, time 0 decimals" =
      make_variation(bench_geom_bar(TRUE, decimals = 0), decimals = c(Accuracy = 3, F1 = 1))),
  values = list(
    "Bar values outside" = make_variation(bench_geom_bar(TRUE)),
    "Inside bar values (short bars use outside)" =
      make_variation(bench_geom_bar(TRUE, label_position = "inside"))),
  icons = list(
    "Default text" = base,
    "Icon paths in metadata and a metric group" = make_variation(icons = icon_paths, icon_metric = TRUE)),
  legends = list(
    "Default bottom legends" = base,
    "Top legends" = base + bench_legend(position = "top"),
    "Right legends" = base + bench_legend(position = "right")),
  missing = list(
    "Default NA" = base,
    "Dash in red" = base + theme_bench(na_label = "-", na_colour = "#CB181D"),
    "Cross in red" = base + theme_bench(na_label = "\u00d7", na_colour = "#CB181D"),
    "Empty missing cells" = base + theme_bench(na_label = "")),
  colours = list(
    "Default palette direction and mapping" = base,
    "Reversed Blues palette" = base + bench_scale_fill("Accuracy", reverse = TRUE),
    "Brewer swatches 3 through 7, discrete mapping" =
      base + bench_scale_fill("Accuracy", palette_range = c(3, 7), mapping = "discrete"),
    "Brewer swatches 3 through 7, continuous mapping" =
      base + bench_scale_fill("Accuracy", palette_range = c(3, 7), mapping = "continuous"))
)
