if (sys.nframe() == 0L) {
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  SECTION_DIR <- dirname(normalizePath(gsub("~+~", " ", script, fixed = TRUE), mustWork = TRUE))
}

DATA <- file.path(SECTION_DIR, "data")

TABLES <- data.frame(
  group = c("Table 1", rep("Supplementary Table S1", 5), rep("Supplementary Table S2", 8)),
  title = c("Table 1", "Definitions", "Entry and follow-up", "Model samples",
            "Delayed entry", "Competing risks", "CHARLS", "CHARLS-CI", "ELSA",
            "ELSA-CI", "HRS", "HRS-CI", "SHARE", "SHARE-CI"),
  file = file.path(DATA, c(
    "table_1.csv", "s01/definitions.csv", "s01/entry_and_follow_up.csv",
    "s01/model_samples.csv", "s01/delayed_entry.csv", "s01/competing_risks.csv",
    "s02/charls.csv", "s02/charls_ci.csv", "s02/elsa.csv", "s02/elsa_ci.csv",
    "s02/hrs.csv", "s02/hrs_ci.csv", "s02/share.csv", "s02/share_ci.csv"
  )),
  header_rows = 4L,
  merge_ranges = c(
    "A1:M1;A2:M2;B3:D3;E3:G3;H3:J3;K3:M3", "A1:F2", "A1:K2", "A1:N2", "A1:F2",
    "A1:I2", "A1:F2;A34:F34;A35:F35", "A1:D2", "A1:F2;A39:F39;A40:F40",
    "A1:D2", "A1:F2;A36:F36;A37:F37", "A1:D2", "A1:F2;A35:F35;A36:F36", "A1:D2"
  ),
  order = 0:13
)

cohorts <- c("CHARLS", "ELSA", "HRS", "SHARE")
ink <- "#28323A"
outline <- "#7C91A5"

open_diagram <- function(path, width, height) {
  grDevices::cairo_pdf(path, width = width, height = height, family = "sans")
  graphics::par(mar = rep(.35, 4), xaxs = "i", yaxs = "i")
  graphics::plot.new()
  graphics::plot.window(c(0, 1), c(0, 1))
}

diagram_box <- function(x, y, width, height, title, note = "", fill = "#EBF1F8", wrap = 39L) {
  graphics::rect(x, y, x + width, y + height, col = fill, border = outline, lwd = .85)
  title_lines <- paste(strwrap(title, width = wrap), collapse = "\n")
  graphics::text(x + width / 2, y + height * if (nzchar(note)) .72 else .5,
                 title_lines, font = 2, col = ink, cex = .86)
  if (nzchar(note)) {
    note_lines <- paste(strwrap(note, width = wrap + 5L), collapse = "\n")
    graphics::text(x + width / 2, y + height * .29, note_lines, col = ink, cex = .74)
  }
}

diagram_arrow <- function(x0, y0, x1, y1) {
  graphics::arrows(x0, y0, x1, y1, length = .095, angle = 23, col = outline, lwd = 1.15)
}

figure1 <- function(output) {
  open_diagram(file.path(output, "figure_1.pdf"), 11, 6)
  on.exit(grDevices::dev.off())
  graphics::text(.015, c(.95, .61, .29),
                 c("A  Data preparation", "B  Analysis framework", "C  Statistical analyses"),
                 adj = c(0, .5), font = 2, col = ink, cex = 1.25)
  diagram_box(.02, .73, .22, .145, "Four cohorts", "CHARLS · ELSA · HRS · SHARE", fill = "#EFE9F5")
  diagram_box(.30, .73, .36, .145, "Construct FFI and cognitive index",
              "Performance, functional limitation, sensory and other deficits", fill = "#EFE9F5")
  diagram_box(.72, .73, .26, .145, "Repeated assessments", "Baseline and longitudinal records", fill = "#EFE9F5")
  diagram_arrow(.243, .804, .296, .804)
  diagram_arrow(.663, .804, .716, .804)
  panels <- data.frame(
    x = c(.02, .35, .68),
    title = c("Baseline-entry disease analyses", "Longitudinal FFI and disease",
              "Longitudinal function and cognition"),
    note = c("First valid FFI and disease-specific follow-up", "Repeated FFI and delayed disease-specific entry",
             "Matched FFI, reduced FFI and cognition"),
    methods = c(
      "Baseline FFI distribution · Cox regression · Aalen–Johansen · restricted cubic splines",
      "Delayed-entry longitudinal–survival joint models",
      "Bivariate mixed-effects models and correlations of latent levels and slopes"
    )
  )
  for (i in seq_len(nrow(panels))) {
    x <- panels$x[i]
    diagram_box(x, .39, .30, .15, panels$title[i], panels$note[i])
    diagram_arrow(x + .225, .385, x + .225, .227)
    diagram_box(x, .05, .30, .17, panels$methods[i], fill = "#E6F0E0", wrap = 31L)
  }
}

figure2 <- function(output) {
  rows <- read.csv(file.path(DATA, "figure2_flow.csv"), stringsAsFactors = FALSE)
  keys <- paste(rows$stage, rows$cohort)
  stopifnot(!anyDuplicated(keys), all(!is.na(rows$count)), all(rows$count >= 0))
  lookup <- setNames(rows$count, keys)
  count <- function(stage, cohort = "All") unname(lookup[paste(stage, cohort)])
  shown <- function(stage, cohort = "All") format(count(stage, cohort), big.mark = ",", trim = TRUE)
  stopifnot(
    sum(count("source", cohorts)) == count("source"),
    sum(count("valid_baseline_ffi", cohorts)) == count("valid_baseline_ffi"),
    count("repeated_function_and_cognition") - count("no_shared_visit") == count("bivariate_total")
  )
  open_diagram(file.path(output, "figure_2.pdf"), 14, 7.5)
  on.exit(grDevices::dev.off())
  diagram_box(.01, .85, .98, .115,
              paste0("Four source cohorts | ", shown("source"), " participants"),
              paste(cohorts, shown("source", cohorts), collapse = "   ·   "), wrap = 82L)
  diagram_arrow(.27, .847, .27, .775)
  diagram_arrow(.72, .847, .83, .775)
  diagram_box(.01, .67, .55, .10,
              paste("First valid FFI |", shown("valid_baseline_ffi")),
              "Valid wave, date, age and sex. No more than five FFI items missing.", wrap = 68L)
  diagram_box(.67, .67, .32, .10,
              paste("Repeated function and cognition |", shown("repeated_function_and_cognition")),
              "Function and cognition each observed in at least two years. Both functional indices valid.", wrap = 45L)
  for (x in c(.18, .50, .83)) diagram_arrow(x, .666, x, .575)
  diagram_box(.01, .45, .35, .12, "Disease-specific baseline candidates",
              paste("Explicit baseline negative and no earlier positive in",
                    shown("cohort_disease_combinations"), "combinations."), wrap = 45L)
  diagram_box(.40, .45, .24, .12, paste("Repeated FFI |", shown("repeated_ffi")),
              "At least two valid measurements before disease-specific screening.", wrap = 33L)
  diagram_box(.67, .45, .32, .12, "First paired visit",
              paste("Matched FFI, rFFI and cognition.", shown("no_shared_visit"),
                    "had no shared visit. At most five missing items per functional index (ELSA six)."), wrap = 45L)
  endpoints <- data.frame(
    x = c(.01, .179, .348, .517, .727),
    width = c(.155, .155, .155, .195, .263),
    origin = c(.18, .18, .18, .52, .83),
    title = c("Standard disease follow-up", "Cox and spline models", "Aalen–Johansen estimates",
              "Delayed-entry joint models", paste("Bivariate models |", shown("bivariate_total"))),
    note = c(
      "Disease follow-up beyond baseline.",
      "Disease follow-up beyond baseline and seven baseline covariates.",
      "Positive follow-up within the wave-supported mortality window.",
      "At least two accrued FFIs, negative status at entry, no earlier positive and follow-up beyond entry.",
      "Time zero at first paired visit. Compare FFI and rFFI in matched participants and records."
    ),
    wrap = c(21L, 21L, 21L, 25L, 35L)
  )
  for (i in seq_len(nrow(endpoints))) {
    panel <- endpoints[i, ]
    diagram_arrow(panel$origin, .444, panel$x + panel$width / 2, .264)
    diagram_box(panel$x, .08, panel$width, .18, panel$title, panel$note, wrap = panel$wrap)
  }
}

draw <- function(output) {
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  figure1(output)
  figure2(output)
}

if (sys.nframe() == 0L) {
  source(file.path(dirname(SECTION_DIR), "workflow.R"), local = TRUE)
  run_section(SECTION_DIR)
}
