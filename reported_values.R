# Calculate selected manuscript results from the released aggregate inputs.
summarize_reported_values <- function(root, output) {
  cohorts <- c("CHARLS", "ELSA", "HRS", "SHARE")
  disease_unit <- "cohort–disease combinations"
  ffi_hr <- "HR per 0.10 higher FFI"
  slope_hr <- "HR per 0.01 FFI/year"
  ffi_or <- "OR per 0.10 higher FFI"
  result <- list()

  records <- function(source) {
    as.matrix(utils::read.csv(
      file.path(root, source), header = FALSE, colClasses = "character",
      na.strings = NULL, blank.lines.skip = FALSE, check.names = FALSE,
      fileEncoding = "UTF-8"
    ))
  }

  data_rows <- function(source, header = NULL) {
    contents <- records(source)
    first <- 1L
    if (!is.null(header)) {
      first <- which(rowSums(contents == header) > 0L)[1L]
      if (is.na(first)) stop("Missing header in ", source, ": ", header)
    }
    keys <- gsub("[[:space:]]+", " ", trimws(contents[first, ]))
    present_rows <- rowSums(contents != "") > 0L & seq_len(nrow(contents)) > first
    data <- as.data.frame(contents[present_rows, , drop = FALSE], stringsAsFactors = FALSE)
    names(data) <- keys
    data
  }

  cohort_rows <- function(source, header = "Cohort") {
    data <- data_rows(source, header)
    data[data$Cohort %in% cohorts, , drop = FALSE]
  }

  number <- function(value) {
    as.numeric(sub("%$", "", gsub(",", "", trimws(value), fixed = TRUE)))
  }

  visible <- function(value) {
    !is.na(value) & !value %in% c("", "[withheld]", "NA")
  }

  format_number <- function(value) {
    if (visible(value)) sprintf("%.12g", number(value)) else ""
  }

  add <- function(source, metric, value, cohort = "All", outcome = "", scenario = "",
                  unit = "", low = NA, high = NA) {
    if (!visible(value)) return(invisible(NULL))
    result[[length(result) + 1L]] <<- data.frame(
      stage = sub("/.*", "", source), metric = metric, cohort = cohort,
      outcome = outcome, scenario = scenario, value = format_number(value),
      lower_95_ci = format_number(low), upper_95_ci = format_number(high),
      unit = unit, source = source, stringsAsFactors = FALSE
    )
  }

  add_range <- function(source, metric, cohort, value, outcome = "", scenario = "", unit = "") {
    limits <- c(minimum = which.min(number(value)), maximum = which.max(number(value)))
    if (length(limits) != 2L) stop("No values for ", metric, " in ", source)
    for (limit in names(limits)) {
      i <- limits[[limit]]
      add(source, metric, value[i], cohort[i], outcome, trimws(paste(scenario, limit)), unit)
    }
  }

  population <- function() {
    flow <- "01_population/data/figure2_flow.csv"
    data <- data_rows(flow)
    for (i in seq_len(nrow(data))) {
      unit <- if (data$stage[i] == "cohort_disease_combinations") disease_unit else "participants"
      add(flow, data$stage[i], data$count[i], cohort = data$cohort[i], unit = unit)
    }

    definitions <- "01_population/data/s01/definitions.csv"
    data <- cohort_rows(definitions)
    for (cohort in unique(data$Cohort)) {
      outcome <- unique(data$`Target disease`[data$Cohort == cohort])
      add(definitions, "cohort_disease_combinations", length(outcome), cohort, unit = disease_unit)
    }

    source <- "01_population/data/table_1.csv"
    table <- records(source)
    groups <- which(table[, 1L] == "Variables")
    participants <- table[table[, 1L] == "Participants, n (%)", ]
    ages <- table[table[, 1L] == "Age, years, mean (SD)", ]
    alcohol <- which(table[, 1L] == "Alcohol use, n (%)")
    missing <- which(seq_len(nrow(table)) > alcohol & trimws(table[, 1L]) == "Missing")[1L]
    starts <- which(nzchar(table[groups, -1L])) + 1L
    group_values <- list()
    cohort_names <- sub(" .*", "", table[groups, starts])
    age_gaps <- numeric(length(starts))
    for (i in seq_along(starts)) {
      columns <- starts[i] + 0:2
      cohort <- cohort_names[i]
      for (j in columns) {
        group <- table[groups + 1L, j]
        share <- sub(".*\\((.+)%\\)$", "\\1", participants[j])
        group_values[[group]] <- c(group_values[[group]], share)
        add(source, "baseline_frailty_group_share", share, cohort, scenario = group, unit = "percent")
      }
      age_gaps[i] <- diff(number(sub(" .*", "", ages[columns[c(1L, 3L)]])))
      add(source, "baseline_frail_minus_fit_age", age_gaps[i], cohort, unit = "years")
      if (cohort == "SHARE") {
        count <- sum(number(sub(" .*", "", table[missing, columns])))
        total <- sum(number(sub(" .*", "", participants[columns])))
        add(source, "baseline_alcohol_missing", count, cohort, unit = "participants")
        add(source, "baseline_alcohol_missing", 100 * count / total, cohort, unit = "percent")
      }
    }
    for (group in c("Fit", "Frail")) {
      add_range(source, "baseline_frailty_group_share", cohort_names, group_values[[group]],
                scenario = group, unit = "percent")
    }
    add_range(source, "baseline_frail_minus_fit_age", cohort_names, age_gaps, unit = "years")
  }

  validation <- function() {
    source <- "02_validation/data/s05/concurrent_validity.csv"
    data <- cohort_rows(source, "OR")
    first_visit <- data$Sample == "First eligible visit" &
      data$Adjustment == "Age, sex and measured disease burden"
    all_negative <- data$Sample == "All target diagnoses observed and negative"
    family <- rep("", nrow(data))
    family[first_visit] <- "falls"
    family[first_visit & data$Cohort == "SHARE"] <- "SHARE fall concern"
    family[first_visit & data$Outcome == "Low self-rated health"] <- "health"
    family[all_negative] <- "health, all target diagnoses observed and negative"
    for (i in which(nzchar(family))) {
      add(source, "concurrent_validity", data$OR[i], data$Cohort[i], data$Outcome[i],
          paste(data$Sample[i], data$Adjustment[i], sep = "; "), ffi_or,
          data$`95% CI lower`[i], data$`95% CI upper`[i])
    }
    for (name in unique(family[nzchar(family)])) {
      selected <- family == name
      if (sum(selected) > 1L) {
        add_range(source, "concurrent_validity", data$Cohort[selected], data$OR[selected],
                  outcome = name, unit = ffi_or)
      }
    }
    captions <- records(source)[, 1L]
    note <- captions[startsWith(captions, "Note. No consecutive eligible FFI assessments")]
    counts <- regmatches(note, regexec("\\(([0-9,]+) of ([0-9,]+) pairs\\)", note))[[1L]]
    add(source, "eligible_retest_pairs", counts[2L], scenario = "within 3 months", unit = "visit pairs")
    add(source, "eligible_retest_pairs", counts[3L], scenario = "all consecutive eligible assessments", unit = "visit pairs")
  }

  baseline_disease <- function() {
    source <- "03_baseline_disease/data/figure3_distribution.csv"
    data <- data_rows(source)
    stroke <- data[data$outcome == "stroke", ]
    cases <- stroke[stroke$case_group == "Recorded diagnosis", ]
    noncases <- stroke[stroke$case_group == "No recorded diagnosis", ]
    gap <- number(cases$mean_ffi) - number(noncases$mean_ffi[match(cases$cohort, noncases$cohort)])
    add_range(source, "stroke_baseline_ffi_mean_difference", cases$cohort, gap, outcome = "Stroke", unit = "FFI units")

    source <- "03_baseline_disease/data/figure3_cox.csv"
    data <- data_rows(source)
    fully_adjusted <- data[data$tier == "M2", ]
    selected <- fully_adjusted$outcome %in% c("stroke", "lunge") |
      (fully_adjusted$cohort == "ELSA" & fully_adjusted$outcome %in% c("cancre", "parkine"))
    for (i in which(selected)) {
      add(source, "baseline_cox", fully_adjusted$hr[i], fully_adjusted$cohort[i],
          fully_adjusted$label[i], "M2", ffi_hr, fully_adjusted$lower[i], fully_adjusted$upper[i])
    }
    for (outcome in c("Stroke", "Lung disease")) {
      data <- fully_adjusted[fully_adjusted$label == outcome, ]
      add_range(source, "baseline_cox", data$cohort, data$hr, outcome, "M2", ffi_hr)
    }

    source <- "03_baseline_disease/data/s06/by_group_and_horizon.csv"
    risks <- cohort_rows(source)
    risks <- risks[risks$`Death ascertainment window` == "Wave-supported", ]
    examples <- risks$Cohort == "SHARE" & risks$Outcome == "Arthritis" & risks$`FFI group` == "Frail" &
      risks$`Horizon (years)` %in% c("5", "8")
    for (i in which(examples)) {
      scenario <- paste0("Frail; year ", risks$`Horizon (years)`[i], "; Wave-supported")
      add(source, "aalen_johansen", risks$`AJ disease risk (%)`[i], "SHARE", "Arthritis", scenario, "percent",
          risks$`AJ disease lower 95% CI (%)`[i], risks$`AJ disease upper 95% CI (%)`[i])
      add(source, "one_minus_kaplan_meier", risks$`1−KM disease estimate (%)`[i], "SHARE", "Arthritis", scenario, "percent",
          risks$`1−KM lower 95% CI (%)`[i], risks$`1−KM upper 95% CI (%)`[i])
    }

    five <- risks[risks$`Horizon (years)` == "5", ]
    groups <- split(five, interaction(five$Cohort, five$Outcome, drop = TRUE))
    supported <- Filter(function(g) nrow(g) == 3L && all(g$Support == "Supported"), groups)
    estimable <- Filter(function(g) all(visible(g$`AJ disease risk (%)`[g$`FFI group` %in% c("Fit", "Frail")])), supported)
    positive <- sum(vapply(estimable, function(g) {
      aj <- number(g$`AJ disease risk (%)`[match(c("Fit", "Frail"), g$`FFI group`)])
      aj[2L] > aj[1L]
    }, logical(1L)))
    scenario <- "Aalen–Johansen year 5; Wave-supported"
    add(source, "all_three_groups_supported", length(supported), scenario = scenario, unit = disease_unit)
    add(source, "public_frail_fit_risks_available", length(estimable), scenario = scenario, unit = disease_unit)
    add(source, "public_frail_risk_above_fit", positive, scenario = scenario, unit = disease_unit)

    summary_source <- "03_baseline_disease/data/five_year_aj_summary.csv"
    published <- data_rows(summary_source)
    total_positive <- number(published$frail_risk_above_fit_combinations)
    stopifnot(nrow(published) == 1L, number(published$supported_combinations) == length(supported),
              positive <= total_positive, total_positive <= length(supported))
    add(summary_source, "frail_risk_above_fit", total_positive, scenario = scenario, unit = disease_unit)

    paired <- five[five$`FFI group` == "Frail" & five$Support == "Supported" &
                     visible(five$`AJ disease risk (%)`) & visible(five$`1−KM disease estimate (%)`), ]
    add(source, "public_frail_paired_risks_available", nrow(paired), scenario = "year 5; Wave-supported", unit = disease_unit)
    count <- sum(number(paired$`1−KM disease estimate (%)`) > number(paired$`AJ disease risk (%)`))
    add(source, "public_frail_km_risk_above_aj", count, scenario = "year 5; Wave-supported", unit = disease_unit)

    source <- "03_baseline_disease/data/s06/frail_minus_fit.csv"
    data <- cohort_rows(source)
    selected <- data$Cohort == "CHARLS" & data$Outcome == "Arthritis" &
      data$`Death ascertainment window` == "Wave-supported" & data$`Horizon (years)` == "5"
    for (i in which(selected)) {
      add(source, "aalen_johansen_frail_minus_fit", data$`Disease AJ frail minus fit (pp)`[i], "CHARLS", "Arthritis",
          "year 5; Wave-supported", "percentage points", data$`AJ lower 95% CI (pp)`[i], data$`AJ upper 95% CI (pp)`[i])
    }

    source <- "03_baseline_disease/data/s07/aj_by_group.csv"
    data <- cohort_rows(source)
    for (i in which(data$Cohort == "CHARLS" & data$Outcome == "Arthritis")) {
      add(source, "aalen_johansen", data$`5-year AJ disease risk (%)`[i], "CHARLS", "Arthritis",
          paste("year 5", data$Cutoffs[i], data$`FFI group`[i], sep = "; "), "percent",
          data$`Lower 95% CI (%)`[i], data$`Upper 95% CI (%)`[i])
    }
  }

  joint_models <- function() {
    source <- "05_joint_models/data/s08/primary_m2.csv"
    primary <- cohort_rows(source)
    current <- primary[primary$`Joint association structure` == "Current value", ]
    for (outcome in c("Stroke", "Lung Disease", "Psychiatric", "Malignancy")) {
      data <- current[tolower(current$Outcome) == tolower(outcome), ]
      add_range(source, "joint_current_value_hr", data$Cohort, data$`Joint-model HR`, outcome, "M2", ffi_hr)
    }
    q <- current$`BH q (52 hypotheses)`
    for (i in which(visible(q))) {
      if (number(q[i]) >= 0.05) {
        add(source, "joint_current_value_q_at_or_above_point05", q[i], current$Cohort[i], current$Outcome[i], "M2", "BH q")
      }
    }

    slopes <- primary[startsWith(primary$`Coefficient and FFI increment`, "Annual FFI slope") &
                        visible(primary$`Joint-model HR`), ]
    for (structure in c("Instantaneous slope", "Current value and slope")) {
      data <- slopes[slopes$`Joint association structure` == structure, ]
      add(source, "estimable_slopes", nrow(data), scenario = structure, unit = disease_unit)
      add(source, "slopes_above_one", sum(number(data$`Joint-model HR`) > 1), scenario = structure, unit = disease_unit)
      if (structure == "Current value and slope") {
        for (i in which(data$Outcome == "Psychiatric")) {
          add(source, "joint_conditional_slope_hr", data$`Joint-model HR`[i], data$Cohort[i], data$Outcome[i],
              "M2", slope_hr, data$`95% CI, lower`[i], data$`95% CI, upper`[i])
        }
      }
    }
    random <- primary[primary$Outcome == "Psychiatric" & startsWith(primary$`Coefficient and FFI increment`, "Random FFI slope"), ]
    add_range(source, "joint_random_slope_hr", random$Cohort, random$`Joint-model HR`, "Psychiatric", "M2", slope_hr)

    lower_tiers <- "05_joint_models/data/s08/m0_and_m1.csv"
    same_sample <- "05_joint_models/data/s08/m1_on_m2_sample.csv"
    for (path in c(lower_tiers, source, same_sample)) {
      data <- cohort_rows(path)
      selected <- data$`Joint association structure` == "Current value" &
        data$Outcome %in% c("Diabetes", "Cataracts", "Stroke")
      if (path == same_sample) {
        selected <- selected & data$Cohort == "ELSA" & data$Outcome == "Diabetes"
      } else {
        selected <- selected & data$`Survival adjustment tier` != "M1"
      }
      for (i in which(selected)) {
        scenario <- paste0(data$`Survival adjustment tier`[i], "; ", data$`Sample eligibility tier`[i], " sample")
        add(path, "joint_adjustment_comparison_hr", data$`Joint-model HR`[i], data$Cohort[i], data$Outcome[i],
            scenario, ffi_hr, data$`95% CI, lower`[i], data$`95% CI, upper`[i])
        if (path == same_sample) {
          add(path, "joint_adjustment_comparison_sample", data$Participants[i], data$Cohort[i], data$Outcome[i],
              scenario, "participants")
        }
      }
    }

    source <- "05_joint_models/data/s09/longitudinal_joint_models.csv"
    data <- cohort_rows(source)
    selected <- data$`Joint association structure` == "Current value" &
      (data$Outcome == "Stroke" | (data$Cohort == "SHARE" & data$Outcome %in% c("Diabetes", "Hypertension")))
    for (i in which(selected)) {
      add(source, "joint_landmark_current_value_hr", data$`Joint-model HR`[i], data$Cohort[i], data$Outcome[i],
          paste0(data$`Landmark lag (months)`[i], "-month landmark; M2"), ffi_hr,
          data$`95% CI, lower`[i], data$`95% CI, upper`[i])
    }

    source <- "05_joint_models/data/s10/competing_death_disease_models.csv"
    data <- cohort_rows(source)
    for (i in which(data$`Disease association structure` == "Current value")) {
      add(source, "relative_disease_hr_change_with_death", data$`Relative disease HR change (%)`[i],
          data$Cohort[i], data$Outcome[i], unit = "percent")
      add(source, "death_before_diagnosis_hr", data$`Shared-model death HR`[i], data$Cohort[i], data$Outcome[i],
          unit = ffi_hr, low = data$`Death HR lower 95% CI`[i], high = data$`Death HR upper 95% CI`[i])
    }
  }

  cognition <- function() {
    source <- "06_cognition/data/s03/bivariate_correlations.csv"
    data <- cohort_rows(source)
    for (i in which(data$Analysis == "Main" & data$`Functional index` == "FFI" & data$`Measure or model quantity` == "Random slopes")) {
      add(source, "bivariate_model_sample", data$`Model participants`[i], data$Cohort[i], unit = "participants")
    }

    source <- "06_cognition/data/figure5_levels.csv"
    data <- data_rows(source)
    for (i in which(data$index == "FFI" & data$year %in% c("0", "2", "4"))) {
      add(source, "latent_level_correlation", data$estimate[i], data$cohort[i], scenario = paste("FFI; year", data$year[i]),
          unit = "r", low = data$lower[i], high = data$upper[i])
    }
    source <- "06_cognition/data/figure5_slopes.csv"
    data <- data_rows(source)
    for (i in seq_len(nrow(data))) {
      add(source, "random_slope_correlation", data$estimate[i], data$cohort[i], scenario = data$index[i],
          unit = "r", low = data$lower[i], high = data$upper[i])
    }

    source <- "06_cognition/data/s03/diagnostics_and_sensitivity.csv"
    data <- cohort_rows(source)
    for (i in which(data$Analysis == "Max. 5 sensitivity" & data$`Measure or model quantity` == "Random slopes")) {
      scenario <- paste0(data$`Functional index`[i], "; maximum five missing items")
      add(source, "bivariate_model_sample", data$`Model participants`[i], data$Cohort[i], scenario = scenario, unit = "participants")
      add(source, "random_slope_correlation", data$`Random slope r`[i], data$Cohort[i], scenario = scenario,
          unit = "r", low = data$`Lower 95% CI`[i], high = data$`Upper 95% CI`[i])
    }

    source <- "06_cognition/data/s10/shared_death_trajectory_models.csv"
    data <- cohort_rows(source)
    for (i in which(data$`Functional index` == "FFI" & data$`Model-based correlation` == "Random slopes")) {
      add(source, "random_slope_correlation_change_with_death", data$`Change in r with shared death`[i],
          data$Cohort[i], scenario = "FFI", unit = "r difference")
    }

    source <- "06_cognition/data/s10/repeat_measurement_eligibility.csv"
    data <- cohort_rows(source)
    for (i in which(data$Cohort == "ELSA" & data$`Death window (months or local cutoff)` == "Local cutoff")) {
      add(source, "bivariate_eligible_with_local_mortality_support", data$`Repeat eligible with support`[i],
          data$Cohort[i], unit = "participants")
    }
  }

  population()
  validation()
  baseline_disease()
  joint_models()
  cognition()
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(output, "reported_values.csv")
  utils::write.csv(do.call(rbind, result), path, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(path)
}
