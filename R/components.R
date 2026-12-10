# Constructors retain full defaults for first use, but updates apply only fields
# the caller supplied. Keep NULL entries so optional settings can be cleared.
component_update <- function(value, supplied, reset = FALSE) {
  attr(value, "specified") <- supplied
  attr(value, "reset") <- flag(reset, "reset")
  value
}

patch_component <- function(previous, value) {
  supplied <- attr(value, "specified") %or% names(value)
  reset <- isTRUE(attr(value, "reset"))
  fields <- unclass(value)
  attributes(fields) <- list(names = names(fields))
  if (is.null(previous) || reset) return(fields)
  for (name in intersect(supplied, names(fields))) previous[name] <- fields[name]
  previous
}
