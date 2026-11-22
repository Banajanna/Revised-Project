output_directory <- function(default) {
  supplied <- commandArgs(trailingOnly = TRUE)
  if (length(supplied) > 1L) stop("Supply at most one output directory.", call. = FALSE)
  path <- if (length(supplied)) supplied[[1L]] else default
  dir.create(path, showWarnings = FALSE, recursive = TRUE)
  normalizePath(path, mustWork = TRUE)
}

run_results <- function(root, sections, output, include_report = FALSE) {
  if ("04_splines" %in% sections && !requireNamespace("scales", quietly = TRUE)) {
    stop('Install the scales package in R with install.packages("scales").', call. = FALSE)
  }
  helpers <- new.env(parent = environment(run_results))
  source(file.path(root, "table_support.R"), local = helpers, encoding = "UTF-8")
  tables <- list()
  for (section in sections) {
    chapter <- new.env(parent = helpers)
    chapter$SECTION_DIR <- file.path(root, section)
    source(file.path(chapter$SECTION_DIR, "reproduce.R"), local = chapter, encoding = "UTF-8")
    chapter$draw(file.path(output, "figures"))
    if (!is.null(chapter$TABLES) && nrow(chapter$TABLES) > 0L) tables[[section]] <- chapter$TABLES
    if (exists("summarize", envir = chapter, mode = "function", inherits = FALSE)) {
      chapter$summarize(file.path(output, "values"))
    }
  }
  if (length(tables)) {
    helpers$render_tables(file.path(output, "tables"), do.call(rbind, tables))
  }
  if (include_report) {
    source(file.path(root, "reported_values.R"), local = helpers, encoding = "UTF-8")
    helpers$summarize_reported_values(root, file.path(output, "values"))
  }
  message("Publication results written to ", output)
}

run_section <- function(section_dir) {
  root <- dirname(section_dir)
  section <- basename(section_dir)
  default <- file.path(dirname(root), "reproduced_results", section)
  run_results(root, section, output_directory(default))
}
