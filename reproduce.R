# Reproduce the figures, tables and numerical summaries from the supplied CSVs.
# From the release directory, run Rscript reproduce.R [output_directory].
# Tested with R 4.4.3 and scales 1.4.0.
# If needed, run install.packages("scales") in R before reproducing the figures.
# To reproduce one section, run its reproduce.R with an optional output directory.

argument <- grep("^--file=", commandArgs(), value = TRUE)[1L]
script <- gsub("~+~", " ", sub("^--file=", "", argument), fixed = TRUE)
root <- dirname(normalizePath(script, mustWork = TRUE))
source(file.path(root, "workflow.R"), local = TRUE, encoding = "UTF-8")

sections <- c("01_population", "02_validation", "03_baseline_disease",
              "04_splines", "05_joint_models", "06_cognition")
output <- output_directory(file.path(dirname(root), "reproduced_results"))
run_results(root, sections, output, include_report = TRUE)
