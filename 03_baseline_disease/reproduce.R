if (sys.nframe() == 0L) {
  argument <- grep("^--file=", commandArgs(), value = TRUE)[1L]
  script <- gsub("~+~", " ", sub("^--file=", "", argument), fixed = TRUE)
  SECTION_DIR <- dirname(normalizePath(script, mustWork = TRUE))
}

DATA <- file.path(SECTION_DIR, "data")
TABLES <- data.frame(
  group = c(
    "Supplementary Table S4",
    "Supplementary Table S4",
    "Supplementary Table S4",
    "Supplementary Table S4",
    "Supplementary Table S4",
    "Supplementary Table S4",
    "Supplementary Table S6",
    "Supplementary Table S6",
    "Supplementary Table S6",
    "Supplementary Table S7",
    "Supplementary Table S7"
  ),
  title = c(
    "Covariate missingness",
    "Baseline profiles",
    "Delayed-entry profiles",
    "Fixed-formula comparison",
    "Alcohol covariate",
    "Covariate definitions",
    "By group and horizon",
    "Frail minus fit",
    "Full follow-up",
    "AJ by group",
    "KM by group"
  ),
  file = file.path(DATA, c(
    "s04/covariate_missingness.csv",
    "s04/baseline_profiles.csv",
    "s04/delayed_entry_profiles.csv",
    "s04/fixed_formula_comparison.csv",
    "s04/alcohol_covariate.csv",
    "s04/covariate_definitions.csv",
    "s06/by_group_and_horizon.csv",
    "s06/frail_minus_fit.csv",
    "s06/full_follow_up.csv",
    "s07/aj_by_group.csv",
    "s07/km_by_group.csv"
  )),
  header_rows = c(
    4L,
    4L,
    4L,
    4L,
    4L,
    4L,
    7L,
    6L,
    7L,
    7L,
    7L
  ),
  merge_ranges = c(
    "A1:H2",
    "A1:I2",
    "A1:J2",
    "A1:O2",
    "A1:L2",
    "A1:F2",
    "A1:W5",
    "A1:N4",
    "A1:O5",
    "A1:M5",
    "A1:M5"
  ),
  order = c(
    0L,
    1L,
    2L,
    3L,
    4L,
    5L,
    6L,
    7L,
    8L,
    9L,
    10L
  )
)

COHORTS <- c("CHARLS", "ELSA", "HRS", "SHARE")
CATEGORIES <- c("Fit", "Pre-frail", "Frail")
TIER_COLORS <- c(M0 = "#53A668", M1 = "#4C72B0", M2 = "#D78252")
CURVE_COLORS <- c(Fit = "#009884", "Pre-frail" = "#00468B", Frail = "#DC2C26")
INK <- "#28323A"

read_figure <- function(name) {
  utils::read.csv(file.path(DATA, paste0(name, ".csv")), fileEncoding = "UTF-8")
}

open_pdf <- function(path, width, height) {
  device <- if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
  device(path, width = width, height = height, family = "sans")
}

cohort_outcomes <- function(data, cohort) {
  keys <- unique(data[data$cohort == cohort, c("outcome", "label", "panel_order")])
  keys[order(keys$panel_order), , drop = FALSE]
}

figure3 <- function(output) {
  distribution <- read_figure("figure3_distribution")
  cox <- read_figure("figure3_cox")
  stopifnot(nrow(distribution) == 104L, nrow(cox) == 156L)

  open_pdf(file.path(output, "figure_3.pdf"), 14, 13.2)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::layout(rbind(matrix(1:16, ncol = 4L, byrow = TRUE), rep(17L, 4L)),
                   widths = c(1.23, .77, 1.24, 1.34), heights = c(13, 17, 9, 13, 2.2))
  graphics::par(mgp = c(1.64, .40, 0), tcl = -.25, las = 1,
                col.axis = INK, col.lab = INK, fg = INK)
  bar_colors <- rbind(c("#86AF99", "#2E85C9", "#40290C"), c("#C4D9CD", "#96C2E4", "#9F9485"))
  means_colors <- c("#D9504D", "#ECA8A4")
  title_at_left <- function(text) graphics::mtext(text, 3L, line = .55, adj = 0, font = 2, cex = .86)
  x_caption <- function(label) graphics::mtext(label, side = 1, line = 1.45, cex = .67)
  new_panel <- function(x, y) {
    graphics::plot.new()
    graphics::plot.window(x, y, xaxs = "i", yaxs = "i")
  }

  for (i in seq_along(COHORTS)) {
    cohort <- COHORTS[i]
    subsets <- cohort_outcomes(distribution, cohort)
    d <- distribution[distribution$cohort == cohort, ]
    c <- cox[cox$cohort == cohort, ]
    rows <- seq_len(nrow(subsets))
    diagnosis <- d$case_group == "Recorded diagnosis"
    center <- match(d$outcome, subsets$outcome) + ifelse(diagnosis, -.19, .19)
    color_index <- ifelse(diagnosis, 1L, 2L)
    tier_position <- c(M0 = -.21, M1 = 0, M2 = .21)
    c$y <- match(c$outcome, subsets$outcome) + tier_position[c$tier]
    ci_m2 <- c[c$tier == "M2", ]
    vertical <- c(length(rows) + .49, .51)
    stopifnot(nrow(d) == 2L * length(rows), nrow(c) == 3L * length(rows),
              all(is.finite(c$hr)), all(c$lower <= c$hr & c$hr <= c$upper))

    graphics::par(mar = c(2.6, 8.4, 1.9, .3))
    new_panel(c(0, 1.42), vertical)
    left <- rep(0, nrow(d))
    for (j in seq_along(CATEGORIES)) {
      right <- left + d[[c("fit", "pre_frail", "frail")[j]]]
      graphics::rect(left, center - .15, right, center + .15, col = bar_colors[color_index, j], border = NA)
      left <- right
    }
    graphics::text(1.04, center, formatC(as.integer(d$n), format = "d", big.mark = ","),
                   adj = 0, cex = .50, col = INK)
    graphics::axis(1L, at = c(0, .5, 1), labels = c("0%", "50%", "100%"), cex.axis = .70)
    graphics::axis(2L, at = rows, labels = subsets$label, tick = FALSE, line = -.37, cex.axis = .66)
    title_at_left(paste(LETTERS[i], cohort, "· FFI distribution"))

    graphics::par(mar = c(2.6, .4, 1.9, .3))
    mean_ticks <- pretty(c(0, max(d$mean_ffi)), n = 3L)
    new_panel(c(0, max(mean_ticks)), vertical)
    graphics::rect(0, center - .15, d$mean_ffi, center + .15, col = means_colors[color_index], border = NA)
    graphics::axis(1L, at = mean_ticks, cex.axis = .69)
    x_caption("Mean baseline FFI")

    for (point_panel in c(FALSE, TRUE)) {
      limits <- if (point_panel) range(pretty(range(c(c$lower, c$upper, 1)), n = 4L)) else c(0, 1)
      graphics::par(mar = c(2.6, .45, 1.9, .65))
      new_panel(limits, vertical)
      shading <- rows[rows %% 2L == 1L]
      graphics::rect(limits[1L], shading - .46, limits[2L], shading + .46, col = "#EDF3F1", border = NA)
      if (point_panel) {
        graphics::abline(v = 1, col = "#657277", lty = 3)
        graphics::segments(c$lower, c$y, c$upper, c$y, col = TIER_COLORS[c$tier], lwd = .72)
        graphics::points(c$hr, c$y, col = TIER_COLORS[c$tier], pch = 16, cex = .49)
        graphics::axis(1L, at = pretty(limits, n = 4L), cex.axis = .67)
        x_caption("Hazard ratio per 0.10 higher baseline FFI")
      } else {
        text_row <- match(ci_m2$outcome, subsets$outcome)
        intervals <- sprintf("%.4f (%.4f to %.4f)", ci_m2$hr, ci_m2$lower, ci_m2$upper)
        graphics::text(.03, text_row, intervals, adj = 0, cex = .60, col = INK)
        graphics::text(.97, text_row, ci_m2$p_display, adj = 1, cex = .60, col = INK)
        title_at_left(paste(LETTERS[i + 4L], cohort, "· HR (95% CI)"))
        graphics::mtext("P", 3L, line = .55, adj = .96, font = 2, cex = .73)
      }
    }
  }
  graphics::par(mar = rep(0, 4L))
  new_panel(c(0, 1), c(0, 1))
  graphics::legend("center",
                   c(CATEGORIES, "Mean FFI with diagnosis", "Mean FFI without diagnosis", names(TIER_COLORS)),
                   fill = c(bar_colors[1L, ], means_colors, TIER_COLORS), border = NA,
                   bty = "n", horiz = TRUE, cex = .72)
}

step_path <- function(x, y) {
  list(x = rep(x, each = 2L)[-1L], y = rep(y, each = 2L)[-2L * length(y)])
}

draw_curve <- function(series, color) {
  series <- series[order(series$year), , drop = FALSE]
  if (!nrow(series)) return(invisible(NULL))

  # A discontinuity in reported half-year points starts a separate segment.
  segment <- cumsum(c(TRUE, diff(series$year) > .51))
  for (run in split(series, segment)) {
    complete <- is.finite(run$lower_pct) & is.finite(run$upper_pct)
    band_ids <- cumsum(c(TRUE, diff(complete) != 0))
    for (band in split(run[complete, ], band_ids[complete])) {
      if (nrow(band) < 2L) next
      low <- step_path(band$year, band$lower_pct)
      high <- step_path(band$year, band$upper_pct)
      graphics::polygon(c(low$x, rev(high$x)), c(low$y, rev(high$y)),
                       col = grDevices::adjustcolor(color, alpha.f = .16), border = NA)
    }
    graphics::lines(run$year, run$estimate_pct, type = "s", col = color, lwd = 1.07)
  }
}

supplementary_s1 <- function(output) {
  panels <- read_figure("supplementary_figure_s1_panels")
  curves <- read_figure("supplementary_figure_s1_curves")
  stopifnot(nrow(panels) == 52L, all(curves$year * 2 == round(curves$year * 2)))
  open_pdf(file.path(output, "supplementary_figure_s1.pdf"), 12, 12.5)
  on.exit(grDevices::dev.off(), add = TRUE)
  for (cohort in COHORTS) {
    outcomes <- panels[panels$cohort == cohort, ]
    outcomes <- outcomes[order(outcomes$panel_order), ]
    n <- nrow(outcomes)
    n_rows <- ceiling(n / 3)
    grid_ids <- c(seq.int(2L, n + 1L), rep(0L, 3L * n_rows - n))
    page_layout <- rbind(rep(1L, 3L), matrix(grid_ids, ncol = 3L, byrow = TRUE), rep(n + 2L, 3L))
    graphics::layout(page_layout, heights = c(.64, rep(1.35, n_rows), .42))
    graphics::par(mar = c(0, 3, 0, .6), mgp = c(1.55, .42, 0), tcl = -.25, las = 1,
                  col.axis = INK, col.lab = INK, fg = INK)
    graphics::plot.new()
    graphics::text(.01, .61, cohort, adj = 0, font = 2, cex = 1.46, col = INK)
    graphics::legend("right", CATEGORIES, col = CURVE_COLORS[CATEGORIES], lty = 1,
                     lwd = 1.1, horiz = TRUE, bty = "n", cex = .83)
    for (i in seq_len(n)) {
      panel <- outcomes[i, ]
      graphics::par(mar = c(2.75, 3.5, 1.55, .8))
      graphics::plot.new()
      graphics::plot.window(c(0, panel$x_max), c(0, panel$y_max_pct), xaxs = "i", yaxs = "i")
      data <- curves[curves$cohort == cohort & curves$outcome == panel$outcome, ]
      for (group in CATEGORIES) draw_curve(data[data$group == group, ], CURVE_COLORS[group])
      graphics::axis(1, at = pretty(c(0, panel$x_max), n = 4L), cex.axis = .69)
      graphics::axis(2, at = pretty(c(0, panel$y_max_pct), n = 3L), cex.axis = .69)
      graphics::title(main = paste(panel$label, "· Gray P", panel$gray_p_display), adj = 0, line = .38, cex.main = .77)
      graphics::mtext("Years since baseline", 1L, line = 1.62, cex = .68)
      graphics::mtext("Cumulative incidence (%)", 2L, line = 2.05, las = 0, cex = .63)
    }
    graphics::par(mar = c(0, 3, 0, .6))
    graphics::plot.new()
    graphics::text(.01, .53,
                   "Half-year summary grid. Segments with insufficient disclosure or risk support are omitted.",
                   adj = 0, cex = .72, col = INK)
  }
}

draw <- function(output) {
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  figure3(output)
  supplementary_s1(output)
}

if (sys.nframe() == 0L) {
  source(file.path(dirname(SECTION_DIR), "workflow.R"), local = TRUE, encoding = "UTF-8")
  run_section(SECTION_DIR)
}
