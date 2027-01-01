# Draws the hypertuneR hex sticker: man/figures/logo.png
# Run from the package root, with hypertuneR and ragg installed:
#   Rscript data-raw/logo.R
# The dots are real output: 70 trials of a study that looks for the top of a
# hill. Early trials are pale and scattered, late ones bright and close in. The
# ringed dot is the best one.
library(grid)
library(hypertuneR)
navy <- "#0B1F3A"; ink <- "#F8FAFC"; edge <- "#0072B2"; soft <- "#8FC7EE"

wide <- sqrt(3) / 2
peak <- c(0.515, 0.640)
hill <- function(x, y) {
  u <- (x - peak[1]) * 0.92 + (y - peak[2]) * 0.38
  v <- -(x - peak[1]) * 0.38 + (y - peak[2]) * 0.92
  0.30 * exp(-(u / 0.27)^2 - (v / 0.17)^2) +
    0.70 * exp(-(u / 0.11)^2 - (v / 0.07)^2) +
    0.16 * exp(-((x - 0.20) / 0.10)^2 - ((y - 0.53) / 0.08)^2)
}
study <- create_study("maximize", tpe_sampler(n_startup = 14), seed = 11)
study$optimize(function(trial) {
  hill(trial$suggest_float("x", 0.06, wide - 0.06),
       trial$suggest_float("y", 0.42, 0.86))
}, n_trials = 70)
t <- as.data.frame(trials(study))

w_px <- 1037; h_px <- 1200
ragg::agg_png("man/figures/logo.png", width = w_px, height = h_px, res = 600,
              background = "transparent")
grid.newpage()
pushViewport(viewport(xscale = c(0, wide), yscale = c(0, 1)))
ang <- (90 + 60 * 0:5) * pi / 180
hex <- function(r) list(x = wide / 2 + r * cos(ang), y = 0.5 + r * sin(ang))
inner <- hex(0.475)
grid.polygon(inner$x, inner$y, default.units = "native",
             gp = gpar(fill = navy, col = NA))
# is a point inside the hexagon, `m` away from its edge?
inside <- function(x, y, m = 0) {
  r <- 0.47 * wide - m
  abs(x - wide / 2) <= r &
    abs((x - wide / 2) / 2) + abs(y - 0.5) * wide <= r
}
# the hill, as stepped bands of blue, cut at the edge
pushViewport(viewport(xscale = c(0, wide), yscale = c(0, 1), clip = polygonGrob(
  inner$x / wide, inner$y)))
gx <- seq(0, wide, length.out = 700)
gy <- seq(0.30, 1, length.out = 600)
z <- outer(gx, gy, hill)
levels <- c(0.06, 0.11, 0.17, 0.28, 0.50, 0.78)
shade <- colorRampPalette(c("#122B4F", "#2C6296"))(length(levels))
for (i in seq_along(levels)) {
  for (ring in contourLines(gx, gy, z, levels = levels[i])) {
    grid.polygon(ring$x, ring$y, default.units = "native",
                 gp = gpar(fill = shade[i], col = NA))
  }
}
popViewport()
# trials, oldest first
keep <- inside(t$x, t$y, 0.03)
t <- t[keep, ]
late <- (t$trial - 1) / 69
tone <- colorRamp(c("#8FB3DE", "#CFE3F5", "#E69F00"))(late)
for (i in order(t$trial)) {
  grid.circle(t$x[i], t$y[i], r = unit(0.0105 + 0.004 * late[i], "native"),
              default.units = "native",
              gp = gpar(fill = rgb(tone[i, 1], tone[i, 2], tone[i, 3],
                                   maxColorValue = 255), col = navy, lwd = 0.9))
}
b <- study$best_params
grid.circle(b$x, b$y, r = unit(0.040, "native"), default.units = "native",
            gp = gpar(fill = NA, col = ink, lwd = 2.2))
grid.circle(b$x, b$y, r = unit(0.019, "native"), default.units = "native",
            gp = gpar(fill = ink, col = navy, lwd = 1))
# the border goes on last
outer <- hex(0.5); hole <- hex(0.47)
grid.path(c(outer$x, hole$x), c(outer$y, hole$y), id = rep(1:2, each = 6),
          rule = "evenodd", default.units = "native",
          gp = gpar(fill = edge, col = NA))
popViewport()
grid.text("hypertuneR", x = 0.5, y = 0.292,
          gp = gpar(col = ink, fontsize = 14.5, fontface = "bold",
                    fontfamily = "Inter"))
grid.text("try  \u2022  learn  \u2022  refine", x = 0.5, y = 0.188,
          gp = gpar(col = soft, fontsize = 5.2, fontfamily = "Inter"))
invisible(dev.off())
