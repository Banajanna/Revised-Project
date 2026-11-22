if (sys.nframe() == 0L) {
  argument <- grep("^--file=", commandArgs(), value = TRUE)[1L]
  script <- gsub("~+~", " ", sub("^--file=", "", argument), fixed = TRUE)
  SECTION_DIR <- dirname(normalizePath(script, mustWork = TRUE))
}

DATA <- file.path(SECTION_DIR, "data")
TABLES <- data.frame(
  group = c(
    "Supplementary Table S5",
    "Supplementary Table S5"
  ),
  title = c(
    "Concurrent validity",
    "Threshold reference"
  ),
  file = file.path(DATA, c(
    "s05/concurrent_validity.csv",
    "s05/threshold_reference.csv"
  )),
  header_rows = c(
    6L,
    5L
  ),
  merge_ranges = c(
    "A12:K12;A1:K3;A39:K39;A5:K5;B10:C10;B6:C6;B7:C7;B8:C8;B9:C9;J10:K10;J6:K6;J7:K7;J8:K8;J9:K9",
    "A11:H11;A1:H3"
  ),
  order = c(
    0L,
    1L
  )
)


draw <- function(output) invisible(NULL)

if (sys.nframe() == 0L) {
  source(file.path(dirname(SECTION_DIR), "workflow.R"), local = TRUE, encoding = "UTF-8")
  run_section(SECTION_DIR)
}
