# Run from the repository root. CRAN asset clearance remains a separate manual gate.
`%or_else%` <- function(x, y) if (is.null(x)) y else x
namespace_exports <- function() {
  lines <- readLines("NAMESPACE", warn = FALSE)
  sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", lines, value = TRUE))
}
api_contract <- function() {
  env <- new.env(parent = baseenv())
  for (file in sort(list.files("R", "\\.R$", full.names = TRUE))) sys.source(file, env)
  functions <- sort(namespace_exports())
  list(exports = lapply(stats::setNames(functions, functions), function(name) {
    lapply(formals(env[[name]]), function(arg) paste(deparse(arg, width.cutoff = 500L), collapse = " "))
  }), s3 = sort(grep("^S3method\\(", readLines("NAMESPACE"), value = TRUE)))
}
actual <- api_contract()
expected <- dget("tools/api-contract.dput")
if (!identical(actual, expected)) stop("Public API changed. Review compatibility and update the versioned contract intentionally.")
description <- read.dcf("DESCRIPTION")[1L, ]
people <- eval(parse(text = description[["Authors@R"]]))
maintainer <- Filter(function(person) "cre" %in% person$role, as.list(people))
stopifnot(length(maintainer) == 1L)
contact <- maintainer[[1L]]$email
if (length(contact) != 1L || !grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", contact)) stop("One valid maintainer contact is required.")
if (grepl("noreply|no-reply|example\\.(com|org|net)", contact, ignore.case = TRUE)) {
  stop("Replace the noreply/placeholder maintainer address with a monitored address.")
}
stopifnot(any(vapply(as.list(people), function(person) "cph" %in% person$role, logical(1))))
stopifnot(grepl("^([[:alpha:]])[[:alnum:].]*$", description[["Package"]]),
          nchar(description[["Package"]]) >= 2L,
          grepl("^[0-9]+([.-][0-9]+)+$", description[["Version"]]))
for (field in c("License", "Copyright", "URL", "BugReports", "Encoding")) {
  if (is.na(description[[field]]) || !nzchar(description[[field]])) stop("Missing metadata: ", field)
}
# All public functions must resolve to an Rd topic with returns and runnable examples.
rd <- lapply(list.files("man", "\\.Rd$", full.names = TRUE), tools::parse_Rd)
for (name in names(actual$exports)) {
  topics <- Filter(function(topic) any(vapply(topic, function(node) {
    identical(attr(node, "Rd_tag"), "\\alias") && identical(paste0(unlist(node), collapse = ""), name)
  }, logical(1))), rd)
  if (!length(topics)) stop("Undocumented export: ", name)
  tags <- vapply(topics[[1L]], function(node) attr(node, "Rd_tag") %or_else% "", character(1))
  if (!all(c("\\value", "\\examples") %in% tags)) stop("Missing return value or examples: ", name)
  example <- paste0(unlist(topics[[1L]][tags == "\\examples"]), collapse = "")
  if (!length(parse(text = example))) stop("No runnable examples: ", name)
}
cat("Release audit:", length(actual$exports), "public functions; signatures, defaults, S3 registrations, metadata and Rd contracts passed.\n")
