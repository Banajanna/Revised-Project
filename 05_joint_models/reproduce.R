if (sys.nframe() == 0L) {
  argv <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  SECTION_DIR <- dirname(normalizePath(gsub("~+~", " ", argv, fixed = TRUE), mustWork = TRUE))
}
DATA <- file.path(SECTION_DIR, "data")
TABLES <- data.frame(
  group = rep(paste("Supplementary Table", c("S8", "S9", "S10", "S11")), c(3, 2, 2, 5)),
  title = c("Primary M2", "M0 and M1", "M1 on M2 sample", "Baseline Cox",
            "Longitudinal joint models", "Death before disease", "Competing-death disease models",
            "Numerical checks", "Time functions", "Association structures", "Longitudinal diagnostics",
            "Likelihood verification"),
  file = file.path(DATA, c("s08/primary_m2.csv", "s08/m0_and_m1.csv", "s08/m1_on_m2_sample.csv",
                          "s09/baseline_cox.csv", "s09/longitudinal_joint_models.csv",
                          "s10/death_before_disease.csv", "s10/competing_death_disease_models.csv",
                          "s11/numerical_checks.csv", "s11/time_functions.csv",
                          "s11/association_structures.csv", "s11/longitudinal_diagnostics.csv",
                          "s11/likelihood_verification.csv")),
  header_rows = c(4L, 4L, 4L, 4L, 4L, 6L, 6L, 4L, 4L, 4L, 4L, 4L),
  merge_ranges = c("A1:P2", "A1:P2", "A1:P2", "A1:V2", "A1:T2", "A1:Q4", "A1:W4",
                   "A1:X2", "A1:R2", "A1:P2", "A1:AB2", "A1:S2"),
  order = 0:11
)

cohorts <- c("CHARLS", "ELSA", "HRS", "SHARE")
cohort_colors <- c("#00468B", "#7876B1", "#556F55", "#395057")
titles <- c("Current only\nCurrent FFI", "Slope only\nInstantaneous slope",
            "Current + slope\nCurrent FFI", "Current + slope\nInstantaneous slope",
            "Random effects\nIntercept", "Random effects\nSlope")

limits <- list(
  CHARLS = rbind(c(1, 1.6), c(1, 1.8), c(1, 2), c(.6, 1.06), c(1, 2), c(.8, 1.4)),
  ELSA = rbind(c(.96, 1.6), c(.95, 3), c(.80, 1.5), c(.60, 4), c(.80, 1.6), c(.60, 2.5)),
  HRS = rbind(c(1, 1.6), c(1, 4), c(1, 1.6), c(.6, 1.8), c(1, 1.5), c(.8, 2)),
  SHARE = rbind(c(1, 1.5), c(1, 1.6), c(1, 1.6), c(.65, 1), c(1, 1.6), c(.85, 1.3))
)

draw_forest_cell <- function(rows, axis_limits) {
  unit <- grid::unit
  n <- nrow(rows)
  y <- n + 1L - seq_len(n)
  shades <- y[seq.int(1L, n, by = 2L)]
  grid::grid.rect(y = unit(shades, "native"), height = unit(.94, "native"),
                  gp = grid::gpar(fill = "#EEF2F1", col = NA))
  xlim <- log(axis_limits)
  grid::grid.lines(x = unit(c(0, 0), "native"), y = unit(c(0, 1), "npc"),
                   gp = grid::gpar(col = "#819095", lty = 3, lwd = .7))
  ok <- rows$status == "OK"
  estimate <- rows[ok, ]
  cy <- y[ok]
  colors <- ifelse(estimate$lower > 1, "#A74436", ifelse(estimate$upper < 1, "#326289", "#99A9B1"))
  from <- pmax(log(estimate$lower), xlim[1L])
  to <- pmin(log(estimate$upper), xlim[2L])
  displayed <- from <= to
  if (any(displayed)) {
    grid::grid.segments(x0 = unit(from[displayed], "native"), x1 = unit(to[displayed], "native"),
                        y0 = unit(cy[displayed], "native"), y1 = unit(cy[displayed], "native"),
                        gp = grid::gpar(col = colors[displayed], lwd = .9))
  }
  for (side in c(-1, 1)) {
    edge <- xlim[if (side == -1) 1L else 2L]
    clipped <- if (side == -1) log(estimate$lower) < edge else log(estimate$upper) > edge
    yy <- cy[clipped]
    if (length(yy)) {
      dx <- diff(xlim) * .026
      grid::grid.polygon(x = unit(rep(c(edge, edge - side * dx, edge - side * dx), length(yy)), "native"),
        y = unit(rep(yy, each = 3L) + c(0, -.18, .18), "native"),
        id = rep(seq_along(yy), each = 3L), gp = grid::gpar(fill = colors[clipped], col = NA))
    }
  }
  centers <- log(estimate$hr)
  visible <- centers >= xlim[1L] & centers <= xlim[2L]
  if (any(visible)) {
    grid::grid.points(unit(centers[visible], "native"), unit(cy[visible], "native"),
                       pch = 16, size = unit(1.05, "mm"), gp = grid::gpar(col = colors[visible]))
  }
  if (any(!ok)) {
    grid::grid.points(unit(rep(0, sum(!ok)), "native"), unit(y[!ok], "native"),
                       pch = 4, size = unit(1.3, "mm"), gp = grid::gpar(col = "#66777E", lwd = .85))
  }
}

draw <- function(output) {
  data <- utils::read.csv(file.path(DATA, "figure4_joint.csv"), na.strings = "")
  ok <- data$status == "OK"
  if (nrow(data) != 312L || sum(!ok) != 3L || anyDuplicated(data[c("cohort", "outcome", "slot")]) ||
      !all(data$cohort %in% cohorts & data$slot %in% seq_len(6)) ||
      !all(with(data[ok, ], is.finite(lower) & is.finite(hr) & is.finite(upper) &
                lower > 0 & lower <= hr & hr <= upper))) {
    stop("Expected 312 joint-model rows including three marked for optimization review.")
  }
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  filename <- file.path(output, "figure_4.pdf")
  if (capabilities("cairo")) {
    grDevices::cairo_pdf(filename, width = 12, height = 12.9)
  } else {
    grDevices::pdf(filename, width = 12, height = 12.9, useDingbats = FALSE)
  }
  on.exit(grDevices::dev.off(), add = TRUE)

  outcomes <- unique(data[c("cohort", "outcome", "label", "panel_order")])
  counts <- vapply(cohorts, function(cohort) sum(outcomes$cohort == cohort), integer(1))
  stopifnot(identical(unname(counts), c(13L, 17L, 9L, 13L)))
  unit <- grid::unit
  heights <- c(as.vector(rbind(rep(.036, 4L), .772 * counts / sum(counts), rep(.015, 4L))), .024)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(width = .97, height = .97, layout = grid::grid.layout(13, 8,
    heights = unit(heights, "npc"), widths = unit(c(.045, .133, rep(.822 / 6, 6)), "npc"))))
  for (i in seq_along(cohorts)) {
    cohort <- cohorts[i]
    labels <- outcomes[outcomes$cohort == cohort, ]
    labels <- labels[order(labels$panel_order), ]
    n <- nrow(labels)
    header_row <- 3L * (i - 1L) + 1L
    panel_row <- header_row + 1L
    for (label_col in 1:2) {
      grid::pushViewport(grid::viewport(layout.pos.row = panel_row, layout.pos.col = label_col,
                                        yscale = c(.5, n + .5)))
      if (label_col == 1L) {
        grid::grid.text(paste(LETTERS[i], cohort), rot = 90,
                        gp = grid::gpar(col = cohort_colors[i], fontsize = 10, fontface = "bold"))
      } else {
        grid::grid.text(labels$label, x = unit(.96, "npc"), y = unit(n:1, "native"),
                        just = "right", gp = grid::gpar(col = "#28323A", fontsize = 7.4))
      }
      grid::popViewport()
    }

    for (j in seq_along(titles)) {
      rows <- data[data$cohort == cohort & data$slot == j, ]
      rows <- rows[match(labels$outcome, rows$outcome), ]
      stopifnot(nrow(rows) == n, !anyNA(rows$outcome))
      axis_limits <- limits[[cohort]][j, ]
      grid::pushViewport(grid::viewport(layout.pos.row = header_row, layout.pos.col = j + 2L))
      grid::grid.text(titles[j], y = .47, gp = grid::gpar(col = "#28323A", fontsize = 8,
                                                        fontface = "bold", lineheight = .96))
      grid::popViewport()
      grid::pushViewport(grid::viewport(layout.pos.row = panel_row, layout.pos.col = j + 2L))
      grid::pushViewport(grid::viewport(width = .86, xscale = log(axis_limits), yscale = c(.5, n + .5)))
      draw_forest_cell(rows, axis_limits)
      grid::popViewport(2L)
      grid::pushViewport(grid::viewport(layout.pos.row = panel_row + 1L, layout.pos.col = j + 2L))
      grid::pushViewport(grid::viewport(width = .86, xscale = log(axis_limits)))
      ticks <- sort(unique(c(axis_limits, 1)))
      positions <- log(ticks)
      near <- c(FALSE, diff(positions) / diff(log(axis_limits)) < .13)
      grid::grid.segments(x0 = 0, x1 = 1, y0 = 1, y1 = 1, gp = grid::gpar(col = "#858B90", lwd = .6))
      grid::grid.segments(x0 = unit(positions, "native"), x1 = unit(positions, "native"),
                          y0 = 1, y1 = .85, gp = grid::gpar(col = "#858B90", lwd = .6))
      tick_labels <- vapply(ticks, format, character(1), trim = TRUE, scientific = FALSE)
      grid::grid.text(tick_labels, x = unit(positions, "native"), y = ifelse(near, .18, .56),
                      gp = grid::gpar(col = "#28323A", fontsize = 6.6))
      grid::popViewport(2L)
    }
  }
  grid::pushViewport(grid::viewport(layout.pos.row = 13, layout.pos.col = 3:8))
  grid::grid.text(paste("Fully adjusted delayed-entry models. Arrows mark intervals outside the plotted scale.",
                       "× indicates optimization review."),
                   x = .01, just = "left", gp = grid::gpar(col = "#28323A", fontsize = 8.5))
  grid::popViewport(2L)
  invisible(filename)
}

if (sys.nframe() == 0L) {
  source(file.path(dirname(SECTION_DIR), "workflow.R"), local = TRUE)
  run_section(SECTION_DIR)
}
