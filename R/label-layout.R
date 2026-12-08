# Project individual lines so a short second line does not reserve the full
# width of the first at both ends of a rotated label.
label_axes <- function(labels, angle, em, measure) {
  theta <- (angle %% 360) * pi / 180
  sn <- sin(theta)
  cs <- cos(theta)
  if (abs(sn) < 1e-12) sn <- 0
  if (abs(cs) < 1e-12) cs <- 0
  metrics <- vapply(labels, function(label) {
    lines <- strsplit(label, "\n", fixed = TRUE)[[1]]
    w <- vapply(lines, measure, numeric(1), USE.NAMES = FALSE)
    leading <- em * 1.44
    half <- em * .575
    h <- (length(w) - 1) * leading + 2 * half
    dy <- (seq_along(w) - (length(w) + 1) / 2) * leading
    tilt <- if (cs == 0) 1 else min(1, max(w) * abs(sn) / (h * abs(cs)))
    just <- .5 + .5 * sign(sn) * tilt
    low <- -just * w
    high <- (1 - just) * w
    xmin <- min(pmin(low * cs, high * cs) + dy * sn) - half * abs(sn)
    xmax <- max(pmax(low * cs, high * cs) + dy * sn) + half * abs(sn)
    top <- min(-pmax(low * sn, high * sn) + dy * cs) - half * abs(cs)
    bottom <- max(-pmin(low * sn, high * sn) + dy * cs) + half * abs(cs)
    slot <- if (sn == 0) xmax - xmin else min(xmax - xmin, h / abs(sn))
    c(just = just, low = min(low), high = max(high), height = h, xmin = xmin,
      xmax = xmax, top = top, bottom = bottom, slot = slot)
  }, numeric(9))
  c(as.list(as.data.frame(t(metrics))), list(sn = sn, cs = cs))
}

# Two parallel rectangles separate along their text axis or its normal.
# A shallow label can reach past its immediate neighbour.
space_rotated_labels <- function(widths, a) {
  if (a$cs == 0 || a$sn == 0) return(widths)
  centres <- cumsum(widths) - widths / 2
  shift <- 0
  for (i in seq_along(widths)[-1L]) {
    prev <- seq_len(i - 1L)
    dy <- a$top[prev] - a$top[i]
    along <- if (a$cs > 0) a$high[prev] - a$low[i] else a$high[i] - a$low[prev]
    along <- (along + sign(a$cs) * dy * a$sn) / abs(a$cs)
    across <- ((a$height[prev] + a$height[i]) / 2 - sign(a$sn) * dy * a$cs) / abs(a$sn)
    centres[i] <- centres[i] + shift
    extra <- max(0, centres[prev] + pmin(along, across) + .35 - centres[i])
    widths[i] <- widths[i] + 2 * extra
    centres[i] <- centres[i] + extra
    shift <- shift + 2 * extra
  }
  widths
}
