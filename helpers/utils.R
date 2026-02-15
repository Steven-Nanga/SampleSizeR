# =============================================================================
# SampleSizeR – Utility Functions
# =============================================================================
# Helper functions for validation, formatting, presets, interpretation,
# and report generation.
# =============================================================================

# ---- Input validation -------------------------------------------------------

#' Validate that a value is within range
#' @param val   Value to check
#' @param min_v Minimum allowed
#' @param max_v Maximum allowed
#' @param name  Name of the parameter (for error messages)
#' @return TRUE if valid, character string with error message otherwise
validate_range <- function(val, min_v, max_v, name) {
  if (is.null(val) || is.na(val)) {
    return(paste0(name, " is required."))
  }
  if (!is.numeric(val)) {
    return(paste0(name, " must be numeric."))
  }
  if (val < min_v || val > max_v) {
    return(sprintf("%s must be between %s and %s.", name, min_v, max_v))
  }
  return(TRUE)
}

#' Validate proportion input (0 < p < 1)
validate_proportion <- function(val, name = "Proportion") {
  validate_range(val, 0.001, 0.999, name)
}

#' Validate positive numeric input
validate_positive <- function(val, name = "Value") {
  if (is.null(val) || is.na(val)) return(paste0(name, " is required."))
  if (!is.numeric(val)) return(paste0(name, " must be numeric."))
  if (val <= 0) return(paste0(name, " must be greater than 0."))
  TRUE
}


# ---- Formatting helpers -----------------------------------------------------

#' Format a large number with commas
format_n <- function(n) {
  format(n, big.mark = ",", scientific = FALSE)
}

#' Create a summary data frame from calculation results
make_summary_df <- function(result, design_name) {
  params_df <- data.frame(
    Parameter = names(result$params),
    Value     = sapply(result$params, function(x) {
      if (is.null(x)) "N/A" else as.character(round(x, 6))
    }),
    stringsAsFactors = FALSE
  )
  params_df
}


# ---- Sensitivity analysis data generation -----------------------------------

#' Generate sensitivity data: vary one parameter while holding others constant
#' @param calc_func  The calculation function to call
#' @param vary_param Name of the parameter to vary
#' @param vary_range Numeric vector of values to sweep
#' @param fixed      Named list of fixed parameter values
#' @return data.frame with columns: param_value, sample_size
generate_sensitivity_data <- function(calc_func, vary_param, vary_range, fixed) {
  results <- data.frame(param_value = vary_range, sample_size = NA_real_)
  
  for (i in seq_along(vary_range)) {
    args <- fixed
    args[[vary_param]] <- vary_range[i]
    tryCatch({
      res <- do.call(calc_func, args)
      # Try to extract the best sample size value
      results$sample_size[i] <- if (!is.null(res$n_final)) {
        res$n_final
      } else if (!is.null(res$n_adj)) {
        res$n_adj
      } else if (!is.null(res$n_total)) {
        res$n_total
      } else {
        res$n
      }
    }, error = function(e) {
      results$sample_size[i] <- NA_real_
    })
  }
  results
}


# ---- Confidence level choices -----------------------------------------------

confidence_choices <- c(
  "90% (Z = 1.645)" = 0.90,
  "95% (Z = 1.960)" = 0.95,
  "99% (Z = 2.576)" = 0.99
)

power_choices <- c(
  "80%" = 0.80,
  "85%" = 0.85,
  "90%" = 0.90,
  "95%" = 0.95
)


# ---- Tooltip text -----------------------------------------------------------

tooltips <- list(
  confidence  = "The probability that the confidence interval contains the true population parameter. Common choices: 90%, 95%, 99%.",
  power       = "The probability of detecting an effect if one truly exists (1 \u2212 \u03b2). Typical values: 80% or 90%.",
  proportion  = "The expected prevalence or proportion in the population, based on prior studies or pilot data. Range: 0 to 1.",
  margin      = "The maximum acceptable difference between the sample estimate and the true population value (precision).",
  sigma       = "The expected standard deviation of the outcome variable in the population.",
  deff        = "Design Effect \u2013 the ratio of the variance under cluster sampling to simple random sampling. DEFF = 1 + (m\u22121)\u00d7ICC.",
  icc         = "Intra-Cluster Correlation \u2013 the degree of similarity among individuals within the same cluster. Range: 0 to 1.",
  cluster_size = "The average number of individuals sampled per cluster (e.g., per village, per health facility).",
  pop_size    = "The total size of the population from which the sample is drawn. Used for finite population correction.",
  nonresponse = "The expected proportion of selected individuals who will not respond. Used to inflate the sample size.",
  effect_size = "The minimum difference you want to detect between groups or from a null value.",
  ratio       = "The ratio of control (unexposed) group size to case (exposed) group size.",
  p1          = "Expected proportion in group 1 (e.g., exposed, treatment).",
  p2          = "Expected proportion in group 2 (e.g., unexposed, control).",
  mu1         = "Expected mean in group 1.",
  mu2         = "Expected mean in group 2."
)

#' Create label with tooltip
label_with_tip <- function(label_text, tip_key) {
  tip <- tooltips[[tip_key]]
  if (is.null(tip)) {
    return(label_text)
  }
  tags$span(
    label_text,
    tags$span(
      class = "info-tooltip",
      title = tip,
      `data-toggle` = "tooltip",
      `data-placement` = "right",
      icon("info-circle", class = "text-info ml-1")
    )
  )
}


# ---- Preset Scenarios -------------------------------------------------------
# Common epidemiological and DHS scenarios for quick parameter loading.

presets <- list(
  single_prop = list(
    "Custom"                         = list(),
    "DHS: Vaccination Coverage"      = list(confidence = 0.95, p = 0.70, d = 0.05),
    "DHS: Stunting Prevalence"       = list(confidence = 0.95, p = 0.35, d = 0.05),
    "DHS: Modern Contraceptive Use"  = list(confidence = 0.95, p = 0.40, d = 0.05),
    "HIV Prevalence Survey"          = list(confidence = 0.95, p = 0.05, d = 0.02),
    "Malaria Prevalence"             = list(confidence = 0.95, p = 0.25, d = 0.05),
    "Maximum Variability (p=0.5)"    = list(confidence = 0.95, p = 0.50, d = 0.05),
    "High Precision (d=0.02)"        = list(confidence = 0.95, p = 0.50, d = 0.02)
  ),
  two_prop = list(
    "Custom"                         = list(),
    "RCT: Drug vs Placebo"           = list(confidence = 0.95, power = 0.80, p1 = 0.60, p2 = 0.40),
    "Vaccine Efficacy Trial"         = list(confidence = 0.95, power = 0.90, p1 = 0.10, p2 = 0.30),
    "Intervention: Behavior Change"  = list(confidence = 0.95, power = 0.80, p1 = 0.50, p2 = 0.35)
  ),
  mean_est = list(
    "Custom"                         = list(),
    "Blood Pressure Survey"          = list(confidence = 0.95, sigma = 15, d = 3),
    "BMI Measurement Study"          = list(confidence = 0.95, sigma = 5, d = 1),
    "Hemoglobin Level (g/dL)"        = list(confidence = 0.95, sigma = 2, d = 0.5)
  ),
  two_means = list(
    "Custom"                         = list(),
    "BP: Treatment vs Control"       = list(confidence = 0.95, power = 0.80, sigma = 12, mu1 = 130, mu2 = 125),
    "Weight Loss Intervention"       = list(confidence = 0.95, power = 0.80, sigma = 8, mu1 = 80, mu2 = 75),
    "HbA1c: Drug vs Placebo"         = list(confidence = 0.95, power = 0.90, sigma = 1.5, mu1 = 7.5, mu2 = 7.0)
  ),
  case_control = list(
    "Custom"                         = list(),
    "Smoking & Lung Cancer"          = list(confidence = 0.95, power = 0.80, p1 = 0.60, p2 = 0.30, ratio = 2),
    "Pesticide & Birth Defects"      = list(confidence = 0.95, power = 0.80, p1 = 0.25, p2 = 0.10, ratio = 1),
    "Diet & Colorectal Cancer"       = list(confidence = 0.95, power = 0.80, p1 = 0.40, p2 = 0.25, ratio = 2)
  ),
  cohort = list(
    "Custom"                         = list(),
    "Smoking & CHD Incidence"        = list(confidence = 0.95, power = 0.80, p1 = 0.20, p2 = 0.10, ratio = 1),
    "Occupational Exposure Study"    = list(confidence = 0.95, power = 0.80, p1 = 0.15, p2 = 0.05, ratio = 2),
    "Breastfeeding & Infection"      = list(confidence = 0.95, power = 0.80, p1 = 0.30, p2 = 0.15, ratio = 1)
  ),
  cluster = list(
    "Custom"                         = list(),
    "DHS Cluster Survey (DEFF=1.5)"  = list(confidence = 0.95, p = 0.50, d = 0.05, deff = 1.5),
    "School-Based Survey (DEFF=2.0)" = list(confidence = 0.95, p = 0.30, d = 0.05, deff = 2.0),
    "Village Health Survey"          = list(confidence = 0.95, p = 0.40, d = 0.05, deff = 1.8)
  ),
  dhs_survey = list(
    "Custom"                              = list(),
    "DHS: Under-5 Mortality"              = list(confidence = 0.95, p = 0.08, d = 0.02, deff = 1.5,
                                                  nonresponse = 0.05, cluster_size = 25, num_domains = 1),
    "DHS: Skilled Birth Attendance"       = list(confidence = 0.95, p = 0.60, d = 0.05, deff = 1.5,
                                                  nonresponse = 0.05, cluster_size = 25, num_domains = 1),
    "MICS: Water/Sanitation Access"       = list(confidence = 0.95, p = 0.65, d = 0.05, deff = 2.0,
                                                  nonresponse = 0.10, cluster_size = 20, num_domains = 5),
    "DHS: HIV Prevalence (Regional)"      = list(confidence = 0.95, p = 0.05, d = 0.02, deff = 1.5,
                                                  nonresponse = 0.15, cluster_size = 25, num_domains = 10)
  ),
  power_based = list(
    "Custom"                           = list(),
    "Detect 10% Difference from 50%"   = list(confidence = 0.95, power = 0.80, p0 = 0.50, effect_size = 0.10),
    "Detect 5% Difference from 20%"    = list(confidence = 0.95, power = 0.90, p0 = 0.20, effect_size = 0.05),
    "Rare Event Detection"             = list(confidence = 0.95, power = 0.80, p0 = 0.05, effect_size = 0.03)
  )
)


# ---- Result Interpretation Engine -------------------------------------------
# Generates plain-language interpretation of sample size results.

#' Generate a human-readable interpretation of the calculation result
#' @param result  The result list from a module
#' @return HTML-formatted interpretation string
generate_interpretation <- function(result) {
  design <- result$design
  n_base <- result$base$n
  n_adj  <- result$n_adjusted
  note   <- result$note
  
  # Adjustment description
  adj_text <- if (n_adj > n_base) {
    sprintf(
      "After applying adjustments (finite population correction, non-response, etc.), the required sample increases to <strong>%s</strong>.",
      format_n(n_adj)
    )
  } else {
    "No additional adjustments were applied."
  }
  
  # Design-specific interpretation
  design_text <- switch(design,
    "Single Population Proportion" = sprintf(
      "To estimate a population proportion with the specified precision, you need a minimum of <strong>%s</strong> participants.",
      format_n(n_base)
    ),
    "Two Proportion Comparison" = sprintf(
      "To detect a statistically significant difference between two proportions, you need at least <strong>%s per group</strong> (%s total for both groups).",
      format_n(n_base), format_n(n_base * 2)
    ),
    "Mean Estimation" = sprintf(
      "To estimate the population mean within your specified margin of error, a sample of <strong>%s</strong> is required.",
      format_n(n_base)
    ),
    "Two Means Comparison" = sprintf(
      "To detect a significant difference between two group means, you need <strong>%s per group</strong> (%s total).",
      format_n(n_base), format_n(n_base * 2)
    ),
    "Case-Control Study" = {
      n_total <- if (!is.null(result$base$n_total)) result$base$n_total else n_base * 2
      sprintf(
        "This case-control study requires <strong>%s cases</strong> and <strong>%s controls</strong> (total = %s).",
        format_n(result$base$n_cases), format_n(result$base$n_controls), format_n(n_total)
      )
    },
    "Cohort Study" = {
      sprintf(
        "This cohort study requires <strong>%s exposed</strong> and <strong>%s unexposed</strong> participants (total = %s).",
        format_n(result$base$n_exposed), format_n(result$base$n_unexposed),
        format_n(result$base$n_total)
      )
    },
    "Cluster Sampling Design" = sprintf(
      "Base SRS sample = %s. After cluster adjustment (DEFF = %.2f), the required sample is <strong>%s</strong>.",
      format_n(result$base$n), result$base$deff, format_n(result$base$n_adj)
    ),
    "Finite Population Correction" = sprintf(
      "The infinite-population sample of %s reduces to <strong>%s</strong> after correcting for the finite population.",
      format_n(result$base$n), format_n(result$base$n_f)
    ),
    "DHS-Style Survey" = sprintf(
      "Following the DHS multi-stage methodology: Base = %s \u2192 +DEFF = %s \u2192 +FPC = %s \u2192 +Non-response = <strong>%s</strong>.",
      format_n(result$base$n_base), format_n(result$base$n_cluster),
      format_n(result$base$n_finite), format_n(result$base$n_final)
    ),
    "Power-Based Calculation" = sprintf(
      "To achieve the desired power for detecting the specified effect, a minimum of <strong>%s</strong> participants is required.",
      format_n(n_base)
    ),
    sprintf("The calculated sample size is <strong>%s</strong>.", format_n(n_base))
  )
  
  # Practical guidance
  practical <- if (n_adj > 5000) {
    "<em>Note: This is a large sample. Consider phased data collection, cost optimization, or whether a smaller margin of error is truly needed.</em>"
  } else if (n_adj < 30) {
    "<em>Caution: Very small samples may not satisfy normality assumptions. Consider increasing precision requirements.</em>"
  } else {
    ""
  }
  
  paste(design_text, adj_text, practical, sep = "<br/>")
}


# ---- Clean CSV Export Builder -----------------------------------------------

#' Build a clean, structured data frame for CSV export
#' @param result The module result list
#' @return A data frame suitable for write.csv
build_export_df <- function(result) {
  # Section 1: Summary
  summary_rows <- data.frame(
    Section   = "RESULTS",
    Item      = c("Study Design", "Description", "Base Sample Size",
                  "Adjusted Sample Size", "Date"),
    Value     = c(result$design,
                  if (!is.null(result$subtitle)) result$subtitle else "",
                  as.character(result$base$n),
                  as.character(result$n_adjusted),
                  as.character(Sys.Date())),
    stringsAsFactors = FALSE
  )
  
  # Section 2: Parameters
  params_df <- make_summary_df(result$base, result$design)
  param_rows <- data.frame(
    Section = "PARAMETERS",
    Item    = params_df$Parameter,
    Value   = params_df$Value,
    stringsAsFactors = FALSE
  )
  
  # Section 3: Steps
  all_steps <- c(result$base$steps, result$extra_steps)
  step_rows <- data.frame(
    Section = "CALCULATION STEPS",
    Item    = paste0("Step_", seq_along(all_steps)),
    Value   = all_steps,
    stringsAsFactors = FALSE
  )
  
  # Section 4: Note
  note_rows <- if (!is.null(result$note) && nchar(result$note) > 0) {
    data.frame(Section = "NOTES", Item = "Note", Value = result$note,
               stringsAsFactors = FALSE)
  } else {
    data.frame(Section = character(0), Item = character(0), Value = character(0),
               stringsAsFactors = FALSE)
  }
  
  rbind(summary_rows, param_rows, step_rows, note_rows)
}
