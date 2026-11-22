if (sys.nframe() == 0L) {
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  SECTION_DIR <- dirname(normalizePath(gsub("~+~", " ", script, fixed = TRUE), mustWork = TRUE))
}

DATA <- file.path(SECTION_DIR, "data")

TABLES <- data.frame(
  group = rep(c("Supplementary Table S3", "Supplementary Table S10"), each = 3L),
  title = c("Sample and coverage", "Bivariate correlations", "Diagnostics and sensitivity",
            "Shared-death trajectory models", "Repeat-measurement eligibility", "Fixed follow-up windows"),
  file = file.path(DATA, c(
    "s03/sample_and_coverage.csv", "s03/bivariate_correlations.csv", "s03/diagnostics_and_sensitivity.csv",
    "s10/shared_death_trajectory_models.csv", "s10/repeat_measurement_eligibility.csv",
    "s10/fixed_follow_up_windows.csv"
  )),
  header_rows = c(6L, 6L, 8L, 6L, 5L, 6L),
  merge_ranges = c("A1:P4", "A1:P4", "A1:P6", "A1:N4", "A1:R3", "A1:Q4"),
  order = c(0:2, 23:25)
)

cohorts <- c("CHARLS", "ELSA", "HRS", "SHARE")
index_colors <- c(FFI = "#246893", rFFI = "#A34234")
index_lines <- c(FFI = 1, rFFI = 2)
index_markers <- c(FFI = 16, rFFI = 17)
ink <- "#28323A"
axis_color <- "#858B90"

plot_level <- function(levels, cohort, letter, ticks) {
  rows <- levels[levels$cohort == cohort, ]
  graphics::plot(NA_real_, NA_real_, xlim = range(rows$year), ylim = c(0, .5),
                 axes = FALSE, ann = FALSE, yaxs = "i")
  graphics::abline(h = seq(0, .5, .1), col = "#E5E8E9", lwd = .55)
  for (index in names(index_colors)) {
    series <- rows[rows$index == index, ]
    series <- series[order(series$year), ]
    color <- unname(index_colors[index])
    graphics::polygon(c(series$year, rev(series$year)), c(series$lower, rev(series$upper)),
                      col = grDevices::adjustcolor(color, alpha.f = .14), border = NA)
    graphics::lines(series$year, series$estimate, col = color, lty = index_lines[index], lwd = 1.6)
  }
  graphics::axis(1, at = ticks, col = axis_color, col.ticks = axis_color, tck = -.025)
  graphics::axis(2, at = seq(0, .5, .1), las = 1, col = axis_color, col.ticks = axis_color, tck = -.02)
  graphics::title(xlab = "Years since first paired visit", ylab = "Latent level correlation",
                  main = paste(letter, cohort), adj = 0, cex.main = 1.12, col.main = ink)
  graphics::legend("topright", legend = names(index_colors), col = index_colors,
                   lty = index_lines, lwd = 1.5, horiz = TRUE, bty = "n", cex = .85,
                   inset = c(0, -.16), xpd = NA, text.col = ink)
}

plot_slope <- function(slopes) {
  centers <- match(slopes$cohort, cohorts)
  offsets <- unname(c(FFI = -.13, rFFI = .13)[slopes$index])
  limit <- range(c(slopes$lower, slopes$upper, 0))
  graphics::plot(NA_real_, NA_real_, xlim = limit, ylim = c(4.55, .45), axes = FALSE, ann = FALSE)
  graphics::abline(v = 0, col = axis_color, lty = 3, lwd = 1)
  graphics::segments(slopes$lower, centers + offsets, slopes$upper, centers + offsets,
                     col = index_colors[slopes$index], lwd = 1.25)
  graphics::points(slopes$estimate, centers + offsets, col = index_colors[slopes$index],
                   pch = index_markers[slopes$index], cex = .72)
  graphics::axis(1, col = axis_color, col.ticks = axis_color, tck = -.035)
  graphics::axis(2, at = seq_along(cohorts), labels = cohorts, las = 1, tick = FALSE)
  graphics::title(xlab = "Random slope correlation (95% interval)",
                  main = "E  Correlations between rates of functional and cognitive change",
                  adj = 0, cex.main = 1.12, col.main = ink)
}

draw <- function(output) {
  levels <- read.csv(file.path(DATA, "figure5_levels.csv"), stringsAsFactors = FALSE)
  slopes <- read.csv(file.path(DATA, "figure5_slopes.csv"), stringsAsFactors = FALSE)
  expected <- as.vector(outer(cohorts, names(index_colors), paste))
  stopifnot(
    setequal(paste(levels$cohort, levels$index), expected),
    identical(sort(paste(slopes$cohort, slopes$index)), sort(expected)),
    !anyDuplicated(levels[c("cohort", "index", "year")]),
    all(with(levels, lower <= estimate & estimate <= upper)),
    all(with(slopes, lower <= estimate & estimate <= upper))
  )
  ticks <- list(CHARLS = 0:7, ELSA = 0:4, HRS = seq(0, 14, 2), SHARE = seq(0, 9, 3))
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  grDevices::cairo_pdf(file.path(output, "figure_5.pdf"), width = 10.2, height = 7.4, family = "sans")
  on.exit(grDevices::dev.off())
  graphics::layout(matrix(c(1, 2, 3, 4, 5, 5), ncol = 2, byrow = TRUE), heights = c(1, 1, .82))
  graphics::par(mar = c(3.2, 4.4, 2, 1.25), mgp = c(2.05, .55, 0),
                cex = .82, col = ink, col.axis = ink, col.lab = ink)
  for (i in seq_along(cohorts)) plot_level(levels, cohorts[i], LETTERS[i], ticks[[i]])
  plot_slope(slopes)
}

if (sys.nframe() == 0L) {
  source(file.path(dirname(SECTION_DIR), "workflow.R"), local = TRUE)
  run_section(SECTION_DIR)
}
