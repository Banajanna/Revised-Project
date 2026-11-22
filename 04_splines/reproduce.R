if (sys.nframe() == 0L) {
  argv <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  SECTION_DIR <- dirname(normalizePath(gsub("~+~", " ", argv, fixed = TRUE), mustWork = TRUE))
}
DATA <- file.path(SECTION_DIR, "data")
TABLES <- NULL

cohorts <- c("CHARLS", "ELSA", "HRS", "SHARE")
exposures <- c("Baseline FFI", "Latest observed FFI")
tiers <- c("M0", "M1", "M2")
ffi_grid <- c(.01, seq(.05, .70, by = .05))

spline_data <- function() {
  points <- utils::read.csv(file.path(DATA, "supplementary_figure_s2_splines.csv"))
  if (!all(tolower(points$supported) %in% c("true", "false"))) {
    stop("Every spline point must have a data support flag.")
  }
  points$supported <- tolower(points$supported) == "true"
  outcomes <- unique(points[c("cohort", "outcome", "label", "panel_order")])
  outcomes <- outcomes[order(match(outcomes$cohort, cohorts), outcomes$panel_order), ]
  key <- paste(points$cohort, points$outcome, points$exposure, points$tier)
  if (nrow(outcomes) != 52L || anyDuplicated(outcomes[c("cohort", "outcome")]) ||
      any(!outcomes$cohort %in% cohorts) || length(unique(key)) != 312L ||
      !all(points$exposure %in% exposures & points$tier %in% tiers) ||
      any(!is.finite(points$hr) | points$hr <= 0) ||
      !all(vapply(split(points$ffi, key), function(x) {
        length(x) == length(ffi_grid) && isTRUE(all.equal(sort(x), ffi_grid))
      }, logical(1)))) {
    stop("Expected a complete spline grid for each of 52 cohort–outcome pairs.")
  }
  points$row <- match(paste(points$cohort, points$outcome), paste(outcomes$cohort, outcomes$outcome))
  list(points = points, outcomes = outcomes)
}

draw <- function(output) {
  input <- spline_data()
  points <- input$points
  outcomes <- input$outcomes
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  filename <- file.path(output, "supplementary_figure_s2.pdf")
  if (capabilities("cairo")) {
    grDevices::cairo_pdf(filename, width = 15.2, height = 11.3)
  } else {
    grDevices::pdf(filename, width = 15.2, height = 11.3, useDingbats = FALSE)
  }
  on.exit(grDevices::dev.off(), add = TRUE)

  ramp <- scales::gradient_n_pal(c("#1081C7", "#F4EEED", "#F26363", "#8B0000"),
                                  values = c(0, 1, 4, 12) / 12)
  palette <- function(hr) ramp(pmin(12, hr) / 12)
  unit <- grid::unit
  ink <- "#28323A"
  widths <- c(.035, .125, rep(.84 / 6, 6L))
  heights <- c(.05, .032, .795, .054, .069)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(width = .97, height = .96,
    layout = grid::grid.layout(5, 8, widths = unit(widths, "npc"), heights = unit(heights, "npc"))))
  cohort_colors <- c("#00468B", "#7876B1", "#556F55", "#395057")
  cohort_y <- length(outcomes$cohort) + 1L - seq_len(nrow(outcomes))
  for (column in seq_len(2L)) {
    grid::pushViewport(grid::viewport(layout.pos.row = 3, layout.pos.col = column,
                                      yscale = c(.5, 52.5)))
    if (column == 1L) {
      for (i in seq_along(cohorts)) {
        grid::grid.text(cohorts[i], y = unit(mean(cohort_y[outcomes$cohort == cohorts[i]]), "native"),
                        rot = 90, gp = grid::gpar(fontsize = 10, fontface = "bold", col = cohort_colors[i]))
      }
    } else {
      grid::grid.text(outcomes$label, x = unit(.98, "npc"), y = unit(cohort_y, "native"),
                      just = "right", gp = grid::gpar(fontsize = 7.3, col = ink))
    }
    grid::popViewport()
  }

  for (pane in seq_along(exposures)) {
    columns <- 2L + (pane - 1L) * 3L + seq_along(tiers)
    grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = range(columns)))
    grid::grid.text(paste(LETTERS[pane], exposures[pane]), gp = grid::gpar(fontsize = 13, fontface = "bold", col = ink))
    grid::popViewport()
    for (i in seq_along(tiers)) {
      cell <- points[points$exposure == exposures[pane] & points$tier == tiers[i], ]
      grid::pushViewport(grid::viewport(layout.pos.row = 2, layout.pos.col = columns[i]))
      grid::grid.text(tiers[i], gp = grid::gpar(fontsize = 10, fontface = "bold", col = ink))
      grid::popViewport()
      grid::pushViewport(grid::viewport(layout.pos.row = 3, layout.pos.col = columns[i]))
      grid::pushViewport(grid::viewport(width = .94, xscale = c(.5, 15.5), yscale = c(.5, 52.5)))
      grid::grid.rect(x = unit(match(round(cell$ffi, 2), round(ffi_grid, 2)), "native"),
                      y = unit(53L - cell$row, "native"),
                      width = unit(1, "native"), height = unit(1, "native"),
                      gp = grid::gpar(fill = palette(cell$hr), col = NA))
      for (line in 52.5 - cumsum(as.integer(table(factor(outcomes$cohort, levels = cohorts))))[-4L]) {
        grid::grid.lines(x = c(0, 1), y = unit(rep(line, 2), "native"),
                         gp = grid::gpar(col = "white", lwd = 2))
      }
      grid::popViewport(2L)
      grid::pushViewport(grid::viewport(layout.pos.row = 4, layout.pos.col = columns[i]))
      grid::pushViewport(grid::viewport(width = .94, xscale = c(.5, 15.5)))
      label_y <- rep(c(.82, .55), length.out = length(ffi_grid))
      grid::grid.text(sprintf("%.2f", ffi_grid), x = unit(seq_along(ffi_grid), "native"),
                      y = unit(label_y, "npc"), gp = grid::gpar(fontsize = 6.2, col = ink))
      grid::grid.text("FFI", y = unit(.15, "npc"), gp = grid::gpar(fontsize = 8.5, col = ink))
      grid::popViewport(2L)
    }
  }

  grid::pushViewport(grid::viewport(layout.pos.row = 5, layout.pos.col = 3:4, xscale = c(0, 12)))
  strip <- seq(0, 12, length.out = 241L)
  grid::grid.rect(x = unit(head(strip, -1L) + .025, "native"), y = unit(.63, "npc"),
                  width = unit(.05, "native"), height = unit(.16, "npc"),
                  gp = grid::gpar(fill = palette(head(strip, -1L)), col = NA))
  breaks <- c(0, 1, 4, 8, 12)
  grid::grid.text(breaks, x = unit(breaks, "native"), y = unit(.38, "npc"),
                  gp = grid::gpar(fontsize = 8, col = ink))
  grid::grid.text("Hazard ratio (color scale capped at 12)", y = unit(.12, "npc"),
                  gp = grid::gpar(fontsize = 9, col = ink))
  grid::popViewport(2L)
  invisible(filename)
}

summarize <- function(output) {
  input <- spline_data()
  outcomes <- input$outcomes
  points <- input$points
  tests <- utils::read.csv(file.path(DATA, "rcs_nonlinearity.csv"))
  expected_pairs <- paste(outcomes$cohort, outcomes$outcome)
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  if (nrow(tests) != 312L || !all(is.finite(tests$p_nonlinear) & tests$p_nonlinear >= 0 & tests$p_nonlinear <= 1)) {
    stop("Expected 312 valid spline nonlinearity tests.")
  }
  tests$q_bh_52 <- NA_real_
  contrasts <- list()
  for (exposure in exposures) {
    for (tier in tiers) {
      family <- which(tests$exposure == exposure & tests$tier == tier)
      if (length(family) != 52L || !setequal(paste(tests$cohort[family], tests$outcome[family]), expected_pairs)) {
        stop("Every exposure and adjustment tier must contain the same 52 cohort–outcome pairs.")
      }
      tests$q_bh_52[family] <- stats::p.adjust(tests$p_nonlinear[family], method = "BH", n = 52L)
    }
    m2 <- points[points$exposure == exposure & points$tier == "M2", ]
    for (outcome in c("lunge", "cancre")) {
      rows <- m2[m2$outcome == outcome & m2$ffi == .25, ]
      stopifnot(nrow(rows) == 4L, all(rows$supported), all(cohorts %in% rows$cohort))
      contrasts[[length(contrasts) + 1L]] <- data.frame(exposure, outcome = rows$label[1L],
        tier = "M2", ffi = .25, reference_ffi = .10, minimum_hr = min(rows$hr),
        maximum_hr = max(rows$hr), hrs_hr = rows$hr[rows$cohort == "HRS"])
    }
    clinical <- m2[m2$outcome %in% c("hearte", "lunge", "arthre", "stroke") &
                     m2$ffi >= .10 & m2$ffi <= .40, ]
    curves <- split(clinical, list(clinical$cohort, clinical$outcome), drop = TRUE)
    if (length(curves) != 16L || !all(vapply(curves, function(rows) {
      nrow(rows) == 7L && all(rows$supported) && all(diff(rows$hr[order(rows$ffi)]) > 0)
    }, logical(1)))) {
      stop("Expected increasing, supported M2 contrasts from FFI 0.10 to 0.40.")
    }
  }
  utils::write.csv(tests, file.path(output, "rcs_nonlinearity_bh.csv"), row.names = FALSE)
  utils::write.csv(do.call(rbind, contrasts), file.path(output, "rcs_manuscript_contrasts.csv"), row.names = FALSE)
}

if (sys.nframe() == 0L) {
  source(file.path(dirname(SECTION_DIR), "workflow.R"), local = TRUE)
  run_section(SECTION_DIR)
}
