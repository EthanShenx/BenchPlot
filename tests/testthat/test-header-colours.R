header_fixture <- function(local_fill = NULL) {
  benchplot(data.frame(id = c("A", "B"), x = c(.2, .8), y = c(.7, .3)), "id") +
    bench_group("Quality", "x", parent = "Evaluation", palette = "Blues") +
    bench_group("Efficiency", "y", parent = "Evaluation", palette = "Greens",
                header_fill = local_fill)
}

drawn_header <- function(plot, title) {
  shapes <- draw_table(plot, build_layout(plot), 1)
  index <- which(vapply(shapes, function(g) inherits(g, "text") &&
                         identical(g$label, title), logical(1)))
  list(fill = shapes[[index - 1L]]$gp$fill, ink = shapes[[index]]$gp$col)
}

test_that("row stripes do not change default light or dark headers", {
  for (style in c("light", "dark")) {
    p <- header_fixture() + theme_bench(header_style = style)
    q <- p + theme_bench(stripe_fill = "#96A0B3")
    for (title in c("Methods", "Evaluation", "Quality", "Efficiency")) {
      expect_identical(drawn_header(q, title), drawn_header(p, title))
    }
    before <- build_layout(p)
    after <- build_layout(q)
    expect_identical(after$th$stripe_fill, "#96A0B3")
    expect_equal(after$cells, before$cells)
    expect_equal(c(after$w, after$h), c(before$w, before$h))
  }
})

test_that("each header fill controls only its target and overrides style", {
  p <- header_fixture()
  targets <- c(method_header_fill = "Methods", parent_header_fill = "Evaluation",
               group_header_fill = "Quality")
  for (parameter in names(targets)) {
    q <- p + do.call(theme_bench, setNames(list("#252525"), parameter))
    expect_identical(drawn_header(q, targets[[parameter]]),
                     list(fill = "#252525", ink = "white"))
    expect_identical(build_layout(q)$th$stripe_fill, "#D9D9D9")
    for (other in setdiff(unname(targets), targets[[parameter]])) {
      expect_identical(drawn_header(q, other), drawn_header(p, other))
    }
  }
  q <- p + theme_bench(header_style = "dark", stripe_fill = "#C5CAD7",
                       method_header_fill = "#D9D9D9", parent_header_fill = "#DADAEB",
                       group_header_fill = "#C6DBEF")
  expect_identical(drawn_header(q, "Methods"), list(fill = "#D9D9D9", ink = "black"))
  expect_identical(drawn_header(q, "Evaluation"), list(fill = "#DADAEB", ink = "black"))
  expect_identical(drawn_header(q, "Quality"), list(fill = "#C6DBEF", ink = "black"))
  expect_identical(drawn_header(q, "Efficiency"), drawn_header(q, "Quality"))
})

test_that("per-group fills take precedence and theme overrides can be reset", {
  p <- header_fixture(local_fill = "#00441B") +
    theme_bench(header_style = "dark", group_header_fill = "#C6DBEF")
  expect_identical(drawn_header(p, "Efficiency"), list(fill = "#00441B", ink = "white"))
  expect_identical(drawn_header(p, "Quality"), list(fill = "#C6DBEF", ink = "black"))
  p <- p + theme_bench(method_header_fill = "#C5CAD7") + theme_bench(fontsize = 8)
  expect_identical(drawn_header(p, "Methods")$fill, "#C5CAD7")
  p <- p + theme_bench(method_header_fill = NULL, group_header_fill = NULL)
  expect_identical(drawn_header(p, "Methods"), list(fill = "#252525", ink = "white"))
  expect_identical(drawn_header(p, "Quality")$ink, "white")
  expect_false(identical(drawn_header(p, "Quality")$fill, "#C6DBEF"))
  expect_identical(drawn_header(p, "Efficiency")$fill, "#00441B")
  for (parameter in c("method_header_fill", "group_header_fill", "parent_header_fill")) {
    expect_error(do.call(theme_bench, setNames(list("invalid-colour"), parameter)), "colour")
    expect_error(do.call(theme_bench, setNames(list(c("red", "blue")), parameter)), "string")
  }
})
