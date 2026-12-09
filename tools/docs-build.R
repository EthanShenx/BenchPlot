# Regenerate the self-contained customization article and its coverage manifest.
# Run from the repository root with BenchPlot and its suggested packages installed.
source("tools/docs-fixture.R")
source("tools/docs-panels.R")
source("tools/docs-cases.R")
if (anyDuplicated(vapply(cases, "[[", character(1), "id"))) stop("Duplicate customization recipe IDs.")
fence <- strrep(intToUtf8(96), 3)
fixture <- readLines("tools/docs-fixture.R")
helpers <- readLines("tools/docs-panels.R")
out <- c("---", 'title: "Customization options"', "output: rmarkdown::html_document", "---", "",
  "This is the shared control catalogue for BenchPlot's three independent plotting options. For complete usage and display instructions, choose [Benchmark table](benchmark-table.html), [Criterion matrix](criterion-matrix.html), or [Sectioned symbol plot](sectioned-symbols.html). Each guide explains its own data format, composition, encodings, display controls, legends and export.",
  "", "Every public control has an executable example and a resulting figure below. Defaults remain the starting point. Comparison panels preserve the same text size and use intrinsic layouts. Header roles and label positions differ between options; consult the display table in the corresponding guide.",
  "", "Jump to [data and scoring](#data-and-scoring), [groups and geometries](#groups-and-geometries), [theme and layout](#theme-and-layout), [visual channels and scales](#visual-channels-and-scales), [metadata and icons](#metadata-and-icons), [legends](#legends), or [export](#export).",
  "", "Select a figure to open it at full resolution.", "", "## Shared example", "",
  "Run this setup once. Each recipe starts independently from these objects. Synthetic measurements include a tied AUROC and missing results so ranking and missing-value choices are visible.",
  "", paste0(fence, "{r customization-setup}"), fixture, fence, "",
  paste0(fence, "{r customization-renderer, include=FALSE}"),
  'knitr::opts_chunk$set(collapse = TRUE, comment = "#>", dev.args = list(bg = "white"))',
  helpers, fence, "",
  "The [API reference](../reference/index.html) documents argument contracts. The [workflow](workflow.html) explains how to choose transformations. See the [language icon catalogue](icons.html) and [full benchmark examples](gallery.html) for additional figures.", "")
coverage <- list()
category <- ""
for (i in seq_along(cases)) {
  item <- cases[[i]]
  env <- new.env(parent = environment())
  tryCatch(eval(parse(text = item$code), env), error = function(e) {
    stop("Recipe '", item$title, "' failed: ", conditionMessage(e), call. = FALSE)
  })
  plots <- eval(parse(text = item$panels), env)
  layout <- panel_layout(plots, item$columns)
  if (item$category != category) {
    category <- item$category
    out <- c(out, paste0("## ", category), "")
  }
  code <- strsplit(item$code, "\n", fixed = TRUE)[[1L]]
  out <- c(out, paste0("### ", item$title), "", item$description, "",
    paste0(fence, "r"), code, fence, "",
    sprintf('%s{r option-%s, echo=FALSE, fig.width=%.4f, fig.height=%.4f, fig.alt="%s"}',
      fence, item$id, layout$w / 25.4, layout$h / 25.4,
      paste0(item$title, ": ", paste(names(plots), collapse = "; "), ".")),
    "local({", paste0("  ", code),
    paste0("  draw_panels(", item$panels, ", columns = ", item$columns, "L)"),
    "})", fence, "")
  for (control in item$controls) {
    coverage[[length(coverage) + 1L]] <- data.frame(
      section = item$id, title = item$title,
      function_name = sub("@.*$", "", control),
      argument = sub("^[^@]*@", "", control), stringsAsFactors = FALSE)
  }
}
writeLines(out, "vignettes/articles/customization.Rmd", useBytes = TRUE)
utils::write.csv(do.call(rbind, coverage), "tools/docs-coverage.csv", row.names = FALSE, na = "")
cat("Generated", length(cases), "illustrated recipes.\n")
