# Work in trained length units. Allocate the remaining range proportionally
# on either side of a small fixed gap, common to every bar on this scale.
bar_parts <- function(scale, end) {
  if (is.null(scale$omit)) return(list(left = mapped_fraction(scale, end)))
  lo <- scale$omit[1]
  hi <- scale$omit[2]
  left_domain <- c(scale$domain[1], lo)
  right_domain <- c(hi, scale$domain[2])
  spans <- c(diff(left_domain), diff(right_domain))
  if (any(is.infinite(spans))) spans <- c(diff(left_domain / 2), diff(right_domain / 2))
  spans <- spans / max(spans)
  gap <- .12
  width <- (1 - gap) * spans / sum(spans)
  left <- width[1] * fraction(min(end, lo), left_domain)
  if (end < hi) return(list(left = left))
  list(left = left, gap = gap, right = width[2] * fraction(end, right_domain))
}

draw_bar <- function(scale, end, x, y, width, height, fill, ink, rect, rule, radius = 0) {
  parts <- bar_parts(scale, end)
  if (parts$left > 0) rect(x, y, width * parts$left, height, fill, ink, radius = radius)
  if (is.null(parts$gap)) return(invisible(NULL))
  start <- x + width * parts$left
  gap <- width * parts$gap
  if (parts$right > 0) rect(start + gap, y, width * parts$right, height, fill, ink, radius = radius)
  for (offset in c(.10, .54)) {
    rule(start + gap * offset, y + .8 * height,
         start + gap * (offset + .35), y + .2 * height)
  }
}
