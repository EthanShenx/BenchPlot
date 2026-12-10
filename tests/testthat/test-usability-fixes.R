update_fixture <- function(geom = "symbol") {
  benchplot(data.frame(Method = c("A", "B", "C"), Score = c(0, .5, 1), Time = c(2, 5, 10)), "Method") +
    bench_group("Quality", "Score", geom, bounds = list(Score = c(0, 1)))
}

test_that("incremental layout edits preserve settings and support clear/reset", {
  p <- update_fixture("square") + bench_layout("matrix", title = "Before",
    strip_colours = c(Quality = "#3182BD"), section_fill = "grey80")
  q <- p + bench_layout(title = "After")
  expect_equal(q$layout$type, "matrix")
  expect_identical(q$layout$strip_colours, p$layout$strip_colours)
  expect_equal(bench_grob(q)$layout_spec$strips[[1]]$fill, "#3182BD")
  expect_identical(bench_data(q), bench_data(p))
  expect_null((q + bench_layout(strip_colours = NULL))$layout$strip_colours)
  r <- q + bench_layout("matrix", reset = TRUE)
  expect_null(r$layout$title)
  expect_null(r$layout$strip_colours)
  expect_equal(r$layout$section_fill, "#E5F5E0")
})

test_that("scale edits preserve independent mappings and explicit NULL clears overrides", {
  p <- update_fixture("bubble") + bench_scale_fill("Quality", palette = "Purples",
    reverse = TRUE, palette_range = c(2, 7), mapping = "continuous", limits = c(0, 1),
    breaks = c(0, .5, 1)) + bench_scale_size("Quality", breaks = c(0, 1), show = FALSE)
  q <- p + bench_scale_fill("Quality", title = "Utility") + bench_scale_size("Quality", title = "Area")
  before <- train_scales(p, bench_data(p))$Quality$fill
  after <- train_scales(q, bench_data(q))$Quality$fill
  expect_identical(after[names(after) != "title"], before[names(before) != "title"])
  expect_equal(q$scales$Quality$size$breaks, c(0, 1))
  expect_false(q$scales$Quality$size$show)
  expect_identical(bench_data(q), bench_data(p))
  r <- q + bench_scale_fill("Quality", title = NULL, palette = NULL, palette_range = NULL, limits = NULL, breaks = NULL)
  expect_null(r$scales$Quality$fill$title)
  expect_null(r$scales$Quality$fill$palette)
  expect_null(r$scales$Quality$fill$palette_range)
  expect_null(r$scales$Quality$fill$limits)
  expect_equal(r$scales$Quality$fill$mapping, "continuous")
  r <- q + bench_scale_fill("Quality", reset = TRUE)
  expect_false(r$scales$Quality$fill$reverse)
  expect_equal(r$scales$Quality$fill$mapping, "discrete")
  expect_false(r$scales$Quality$fill$explicit_mapping)
  expect_null(r$scales$Quality$fill$limits)
  expect_true((r + bench_scale_fill("Quality", mapping = "continuous"))$scales$Quality$fill$explicit_mapping)
  b <- update_fixture("bar") + bench_scale_length("Quality", limits = c(0, 1), omit = c(.6, .8))
  expect_equal((b + bench_scale_length("Quality", title = "Length"))$scales$Quality$length$omit, c(.6, .8))
  expect_null((b + bench_scale_length("Quality", omit = NULL))$scales$Quality$length$omit)
  expect_null((b + bench_scale_length("Quality", reset = TRUE))$scales$Quality$length$limits)
  expect_null((q + bench_scale_size("Quality", reset = TRUE))$scales$Quality$size$breaks)
})

test_that("joint guide titles retain one key and compose without resetting legend options", {
  p <- update_fixture() + bench_group("Resources", "Time", "symbol", direction = "minimize") +
    bench_legend(position = "right", ncol = 2, merge = FALSE, titles = c(Quality = "Quality utility"))
  q <- p + bench_legend(titles = c(Resources = "Efficiency"))
  expect_equal(q$legend$position, "right")
  expect_equal(q$legend$ncol, 2)
  expect_false(q$legend$merge)
  expect_equal(q$legend$titles, list(Quality = "Quality utility", Resources = "Efficiency"))
  s <- train_scales(q, bench_data(q))
  expect_length(guide_list(s, bench_legend()), 2)
  expect_equal(s$Quality$fill$title, "Quality utility")
  expect_equal(s$Resources$fill$title, "Efficiency")
  expect_false(s$Quality$size$show)
  expect_identical(bench_data(q), bench_data(p))
  expect_null((q + bench_legend(titles = NULL))$legend$titles)
  expect_equal((q + bench_legend(reset = TRUE))$legend$position, "bottom")
  expect_error(bench_grob(q + bench_legend(titles = c(Typo = "Title"))), "Available groups")
  expect_error(bench_grob(q + bench_scale_fill("Quality", title = "Colour")), "no combined symbol guide")
  expect_error(bench_legend(titles = "Untargeted"), "names")
})

test_that("symbol guides reserve actual glyph widths in every layout and placement", {
  for (type in c("table", "matrix", "sectioned")) {
    for (position in c("bottom", "right", "top")) {
      for (separate in c(FALSE, TRUE)) {
        for (row_h in c(4.3, 9)) {
          d <- data.frame(Method = c("A", "B", "C"), Score = c(0, .5, 1), Dataset = "X")
          p <- benchplot(d, "Method", section = if (type == "sectioned") "Dataset" else NULL) +
            bench_group("Quality", "Score", "symbol") + bench_layout(type) +
            theme_bench(row_height = row_h) + bench_legend(position = position)
          if (separate) p <- p + bench_scale_size("Quality", breaks = seq(0, 1, .2), title = "Score area")
          l <- bench_grob(p)$layout_spec
          for (box in unlist(l$guides, recursive = FALSE)) {
            if (!any(box$glyph_widths > 0)) next
            xx <- guide_positions(box$scale) * (box$w - 2 * box$inset)
            gap <- diff(xx) - (head(box$glyph_widths, -1) + tail(box$glyph_widths, -1)) / 2
            expect_true(all(gap >= .25 - 1e-8))
            expect_gte(box$inset, max(box$glyph_widths) / 2)
          }
          expect_gt(l$key_gap, 0)
        }
      }
    }
  }
  p <- update_fixture() + bench_scale_fill("Quality", title = "Utility")
  size <- train_scales(p, bench_data(p))$Quality$size
  expect_equal(size$breaks, c(0, .5, 1))
  expect_equal(guide_labels(size), c("0", "0.5", "1"))
  expect_length(train_scales(update_fixture(), bench_data(update_fixture()))$Quality$fill$breaks, 6)
})

test_that("direction labels respect explicit units and have unambiguous controls", {
  base <- benchplot(data.frame(Method = c("A", "B"), Time = c(2, 5)), "Method")
  p <- base + bench_group("Runtime", "Time", "bar", direction = "minimize")
  expect_equal(tail(bench_grob(p)$layout_spec$labels, 1), "Time (lower)")
  q <- base + bench_group("Runtime", "Time", "bar", direction = "minimize", labels = "Time (s)")
  expect_equal(tail(bench_grob(q)$layout_spec$labels, 1), "Time (s)")
  expect_equal(tail(bench_grob(q + theme_bench(direction_label = "text"))$layout_spec$labels, 1),
    "Time (s) (lower is better)")
  expect_equal(tail(bench_grob(p + theme_bench(direction_label = "none"))$layout_spec$labels, 1), "Time")
  expect_identical(bench_data(p), bench_data(q))
})

test_that("import and composition errors identify values, input rows and recovery", {
  d <- data.frame(Method = c("A", "B", "C"), AUROC = c(.1, .5, .9))
  expect_error(benchplot(d, "Methd"), "Did you mean 'Method'.*Available columns")
  expect_error(benchplot(d, "Method") + bench_group("Quality", "AURO"), "Did you mean 'AUROC'")
  bad <- d; bad$AUROC <- c("0.1", "failed", "0.9")
  expect_error(benchplot(bad, "Method") + bench_group("Quality", "AUROC"), "rows 2.*failed.*explicit NA")
  bad$AUROC <- c(.1, Inf, NaN)
  expect_error(benchplot(bad, "Method") + bench_group("Quality", "AUROC"), "rows 2, 3: Inf, NaN")
  bad <- d; bad$Method <- c("A", "B", "A"); bad$Dataset <- c("X", "X", "Y")
  expect_error(benchplot(bad, "Method"), "'A' at input rows 1, 3.*section = ")
  expect_s3_class(benchplot(bad, "Method", section = "Dataset"), "benchplot")
  bad$Dataset[3] <- "X"
  expect_error(benchplot(bad, "Method", section = "Dataset"), "'A' in section 'X' at input rows 1, 3")
  d$Method[2] <- NA
  expect_error(benchplot(d, "Method"), "Missing 'Method' at input rows 2")
  p <- update_fixture()
  expect_error(p + bench_group("Quality", "Score"), "does not replace.*Edit the original")
})
