# This runs in CI before rendering the site, so new public arguments cannot be
# added without an example and a resulting customization figure.
library(BenchPlot)
coverage <- utils::read.csv("tools/docs-coverage.csv", stringsAsFactors = FALSE,
                            na.strings = character())
functions <- sort(getNamespaceExports("BenchPlot"))
functions <- functions[startsWith(functions, "bench") | functions == "theme_bench"]
expected <- unlist(lapply(functions, function(name) {
  arguments <- names(formals(getExportedValue("BenchPlot", name)))
  paste0(name, "@", if (length(arguments)) arguments else "")
}), use.names = FALSE)
actual <- paste0(coverage$function_name, "@", coverage$argument)
missing <- setdiff(expected, actual)
obsolete <- setdiff(actual, expected)
if (length(missing)) stop("Undocumented public controls: ", paste(missing, collapse = ", "))
if (length(obsolete)) stop("Obsolete documentation controls: ", paste(obsolete, collapse = ", "))
article <- paste(readLines("vignettes/articles/customization.Rmd"), collapse = "\n")
for (id in unique(coverage$section)) {
  matches <- gregexpr(paste0("option-", id, ","), article, fixed = TRUE)[[1L]]
  if (length(matches) != 1L || matches[1L] < 0) {
    stop("Expected exactly one figure for customization recipe: ", id)
  }
}
cat("Covered", sum(lengths(lapply(functions, function(n) formals(getExportedValue("BenchPlot", n))))),
    "public arguments across", length(functions), "functions and",
    length(unique(coverage$section)), "illustrated recipes.\n")
