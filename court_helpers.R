## Drawing helpers for "Space Jammed" (base R only).
## You do not need to understand this code to complete the module.
##
##   draw_court()  adds court lines to a plot that is already open
##   new_court()   opens an empty plot with the shape of a court
##   court_map()   colors the court by a value and adds a readable color key
##   beyond_arc()  is TRUE for locations behind the three-point line

# Height (feet) where the straight corner line meets the three-point arc
corner_y <- sqrt(23.75^2 - 22^2)

beyond_arc <- function(x, y) {
  ifelse(y < corner_y, abs(x) > 22, sqrt(x^2 + y^2) > 23.75)
}

# Points along part of a circle
arc <- function(cx, cy, r, from, to, n = 200) {
  t <- seq(from, to, length.out = n)
  list(x = cx + r * cos(t), y = cy + r * sin(t))
}

draw_court <- function(col = "grey25", three = TRUE) {
  rect(-25, -5.25, 25, 41.75, border = col)                    # boundary
  rect(-8, -5.25, 8, 13.75, border = col)                      # paint
  lines(arc(0, 13.75, 6, 0, pi), col = col)                    # free-throw circle
  lines(arc(0, 0, 0.75, 0, 2 * pi), col = col)                 # rim
  segments(-3, -1.25, 3, -1.25, col = col)                     # backboard
  restricted <- arc(0, 0, 4, pi, 0)
  lines(c(-4, restricted$x, 4), c(-1.25, restricted$y, -1.25), col = col)
  if (three) {
    a <- atan2(corner_y, 22)
    top <- arc(0, 0, 23.75, pi - a, a)
    lines(c(-22, top$x, 22), c(-5.25, top$y, -5.25), col = col)
  }
  lines(arc(0, 41.75, 6, pi, 2 * pi), col = col)               # center circle
}

new_court <- function(ylim = c(-5.25, 32), main = "") {
  plot(NULL, xlim = c(-25, 25), ylim = ylim, asp = 1, axes = FALSE,
       xlab = "", ylab = "", main = main, xaxs = "i", yaxs = "i")
}

# x and y are the centers of the grid cells, z is a matrix with one row per x
# and one column per y. breaks are the limits of the color classes.
court_map <- function(x, y, z, breaks, col, main = "", key_title = "",
                      line_col = "grey30", labels = NULL) {
  old <- par(mar = c(0.5, 0.5, 2.5, 0.5) + c(5, 0, 0, 0))
  on.exit(par(old))
  # Values outside the breaks are given the first or last color
  z[] <- pmin(pmax(z, min(breaks)), max(breaks))
  new_court(main = main)
  image(x, y, z, breaks = breaks, col = col, add = TRUE, useRaster = TRUE)
  draw_court(line_col)
  if (is.null(labels)) {
    b <- as.character(signif(breaks, 3))
    labels <- paste(head(b, -1), "to", tail(b, -1))
  }
  usr <- par("usr")
  legend(x = mean(usr[1:2]), y = usr[3], xjust = 0.5, yjust = 1, xpd = NA,
         legend = labels, fill = col, ncol = 3, bty = "n", cex = 0.8,
         title = key_title)
}
