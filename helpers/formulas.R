# =============================================================================
# SampleSizeR – Formulas Module
# =============================================================================
# Contains all sample-size calculation formulas used in public health research,
# DHS-type surveys, and clinical studies.
#
# Each function is self-contained, documented, and returns a list with:
#   - n         : raw computed sample size
#   - formula   : LaTeX string of the formula
#   - steps     : character vector of step-by-step explanation
#   - params    : named list of the input parameters used
# =============================================================================

# ---- Z-value helper ---------------------------------------------------------
#' Get Z critical value from confidence level or alpha
#' @param confidence Confidence level (e.g. 0.95)
#' @return Z critical value (e.g. 1.96)
get_z_value <- function(confidence) {
  qnorm(1 - (1 - confidence) / 2)
}

#' Get Z-beta value from power
#' @param power Statistical power (e.g. 0.80)
#' @return Z-beta value (e.g. 0.8416)
get_z_beta <- function(power) {
  qnorm(power)
}


# =============================================================================
# 1. Single Population Proportion (Cross-Sectional Study)
# =============================================================================
# Formula:  n = Z^2 * p * (1 - p) / d^2
#
# Where:
#   Z = Z critical value for given confidence level
#   p = expected proportion
#   d = margin of error (precision)
# =============================================================================
calc_single_proportion <- function(confidence, p, d) {
  z <- get_z_value(confidence)
  n <- (z^2 * p * (1 - p)) / (d^2)
  n <- ceiling(n)

  list(
    n       = n,
    formula = "$$n = \\frac{Z^2 \\cdot p(1-p)}{d^2}$$",
    steps   = c(
      sprintf("Step 1: Determine Z value for %.0f%% confidence level: Z = %.4f", confidence * 100, z),
      sprintf("Step 2: Plug in expected proportion p = %.4f", p),
      sprintf("Step 3: Set margin of error d = %.4f", d),
      sprintf("Step 4: Compute numerator: Z² × p × (1−p) = %.4f² × %.4f × %.4f = %.4f",
              z, p, 1 - p, z^2 * p * (1 - p)),
      sprintf("Step 5: Compute denominator: d² = %.4f² = %.6f", d, d^2),
      sprintf("Step 6: n = %.4f / %.6f = %.2f", z^2 * p * (1 - p), d^2,
              (z^2 * p * (1 - p)) / d^2),
      sprintf("Step 7: Round up → n = %d", n)
    ),
    params  = list(confidence = confidence, Z = z, p = p, d = d)
  )
}


# =============================================================================
# 2. Two Proportion Comparison (Comparative / RCT Study)
# =============================================================================
# Formula:
#   n = (Z_alpha/2 + Z_beta)^2 * [p1(1-p1) + p2(1-p2)] / (p1 - p2)^2
#
# Where:
#   Z_alpha/2 = Z value for significance level (two-sided)
#   Z_beta    = Z value for desired power
#   p1, p2    = expected proportions in each group
# =============================================================================
calc_two_proportions <- function(confidence, power, p1, p2) {
  z_alpha <- get_z_value(confidence)
  z_beta  <- get_z_beta(power)
  
  numerator   <- (z_alpha + z_beta)^2 * (p1 * (1 - p1) + p2 * (1 - p2))
  denominator <- (p1 - p2)^2
  n <- ceiling(numerator / denominator)

  list(
    n       = n,
    formula = "$$n = \\frac{(Z_{\\alpha/2}+Z_\\beta)^2 \\left[p_1(1-p_1)+p_2(1-p_2)\\right]}{(p_1-p_2)^2}$$",
    steps   = c(
      sprintf("Step 1: Z_α/2 for %.0f%% confidence = %.4f", confidence * 100, z_alpha),
      sprintf("Step 2: Z_β for %.0f%% power = %.4f", power * 100, z_beta),
      sprintf("Step 3: p₁ = %.4f, p₂ = %.4f", p1, p2),
      sprintf("Step 4: (Z_α/2 + Z_β)² = (%.4f + %.4f)² = %.4f", z_alpha, z_beta, (z_alpha + z_beta)^2),
      sprintf("Step 5: p₁(1−p₁) + p₂(1−p₂) = %.4f + %.4f = %.4f",
              p1 * (1 - p1), p2 * (1 - p2), p1 * (1 - p1) + p2 * (1 - p2)),
      sprintf("Step 6: (p₁ − p₂)² = (%.4f)² = %.6f", p1 - p2, denominator),
      sprintf("Step 7: n = %.4f / %.6f = %.2f", numerator, denominator, numerator / denominator),
      sprintf("Step 8: Round up → n = %d (per group)", n)
    ),
    params  = list(confidence = confidence, power = power,
                   Z_alpha = z_alpha, Z_beta = z_beta, p1 = p1, p2 = p2)
  )
}


# =============================================================================
# 3. Mean Estimation (Single Mean)
# =============================================================================
# Formula:  n = Z^2 * σ^2 / d^2
#
# Where:
#   Z = Z critical value
#   σ = population standard deviation (estimated)
#   d = margin of error
# =============================================================================
calc_mean_estimation <- function(confidence, sigma, d) {
  z <- get_z_value(confidence)
  n <- (z^2 * sigma^2) / (d^2)
  n <- ceiling(n)

  list(
    n       = n,
    formula = "$$n = \\frac{Z^2 \\sigma^2}{d^2}$$",
    steps   = c(
      sprintf("Step 1: Z value for %.0f%% confidence = %.4f", confidence * 100, z),
      sprintf("Step 2: Estimated standard deviation σ = %.4f", sigma),
      sprintf("Step 3: Margin of error d = %.4f", d),
      sprintf("Step 4: Numerator: Z² × σ² = %.4f² × %.4f² = %.4f", z, sigma, z^2 * sigma^2),
      sprintf("Step 5: Denominator: d² = %.4f² = %.6f", d, d^2),
      sprintf("Step 6: n = %.4f / %.6f = %.2f", z^2 * sigma^2, d^2, (z^2 * sigma^2) / d^2),
      sprintf("Step 7: Round up → n = %d", n)
    ),
    params  = list(confidence = confidence, Z = z, sigma = sigma, d = d)
  )
}


# =============================================================================
# 4. Two Means Comparison (Independent Samples)
# =============================================================================
# Formula:
#   n = (Z_alpha/2 + Z_beta)^2 * 2 * σ^2 / (μ1 - μ2)^2
#
# Where:
#   σ  = common standard deviation (pooled)
#   μ1, μ2 = expected means in each group
# =============================================================================
calc_two_means <- function(confidence, power, sigma, mu1, mu2) {
  z_alpha <- get_z_value(confidence)
  z_beta  <- get_z_beta(power)
  delta   <- abs(mu1 - mu2)
  
  numerator   <- (z_alpha + z_beta)^2 * 2 * sigma^2
  denominator <- delta^2
  n <- ceiling(numerator / denominator)

  list(
    n       = n,
    formula = "$$n = \\frac{(Z_{\\alpha/2}+Z_\\beta)^2 \\cdot 2\\sigma^2}{(\\mu_1-\\mu_2)^2}$$",
    steps   = c(
      sprintf("Step 1: Z_α/2 for %.0f%% confidence = %.4f", confidence * 100, z_alpha),
      sprintf("Step 2: Z_β for %.0f%% power = %.4f", power * 100, z_beta),
      sprintf("Step 3: Common σ = %.4f, μ₁ = %.4f, μ₂ = %.4f", sigma, mu1, mu2),
      sprintf("Step 4: Effect (μ₁ − μ₂) = %.4f", delta),
      sprintf("Step 5: Numerator = (%.4f + %.4f)² × 2 × %.4f² = %.4f",
              z_alpha, z_beta, sigma, numerator),
      sprintf("Step 6: Denominator = %.4f² = %.6f", delta, denominator),
      sprintf("Step 7: n = %.4f / %.6f = %.2f", numerator, denominator, numerator / denominator),
      sprintf("Step 8: Round up → n = %d (per group)", n)
    ),
    params  = list(confidence = confidence, power = power,
                   Z_alpha = z_alpha, Z_beta = z_beta,
                   sigma = sigma, mu1 = mu1, mu2 = mu2)
  )
}


# =============================================================================
# 5. Case-Control Study
# =============================================================================
# Formula (Kelsey et al.):
#   n_cases = [(Z_α/2 + Z_β)^2 * p̄(1-p̄) * (r+1)] / [r * (p1-p2)^2]
#   n_controls = r * n_cases
#
# Where:
#   r   = ratio of controls to cases
#   p1  = proportion of exposure among cases
#   p2  = proportion of exposure among controls
#   p̄   = (p1 + r*p2) / (r + 1)   weighted average proportion
# =============================================================================
calc_case_control <- function(confidence, power, p1, p2, ratio = 1) {
  z_alpha <- get_z_value(confidence)
  z_beta  <- get_z_beta(power)
  
  p_bar <- (p1 + ratio * p2) / (ratio + 1)
  
  numerator   <- (z_alpha + z_beta)^2 * p_bar * (1 - p_bar) * (ratio + 1)
  denominator <- ratio * (p1 - p2)^2
  n_cases     <- ceiling(numerator / denominator)
  n_controls  <- ceiling(ratio * n_cases)

  # Odds ratio
  or_val <- (p1 / (1 - p1)) / (p2 / (1 - p2))

  list(
    n       = n_cases,
    n_cases = n_cases,
    n_controls = n_controls,
    n_total = n_cases + n_controls,
    formula = "$$n_{cases} = \\frac{(Z_{\\alpha/2}+Z_\\beta)^2 \\bar{p}(1-\\bar{p})(r+1)}{r(p_1-p_2)^2}$$",
    steps   = c(
      sprintf("Step 1: Z_α/2 = %.4f, Z_β = %.4f", z_alpha, z_beta),
      sprintf("Step 2: Exposure among cases p₁ = %.4f, among controls p₂ = %.4f", p1, p2),
      sprintf("Step 3: Control-to-case ratio r = %d", ratio),
      sprintf("Step 4: Weighted average p̄ = (%.4f + %d×%.4f)/(%d+1) = %.4f",
              p1, ratio, p2, ratio, p_bar),
      sprintf("Step 5: Odds Ratio = %.4f", or_val),
      sprintf("Step 6: Numerator = (%.4f+%.4f)² × %.4f × %.4f × %d = %.4f",
              z_alpha, z_beta, p_bar, 1 - p_bar, ratio + 1, numerator),
      sprintf("Step 7: Denominator = %d × (%.4f)² = %.6f", ratio, p1 - p2, denominator),
      sprintf("Step 8: n_cases = %.2f → %d", numerator / denominator, n_cases),
      sprintf("Step 9: n_controls = %d × %d = %d", ratio, n_cases, n_controls),
      sprintf("Step 10: Total sample = %d + %d = %d", n_cases, n_controls, n_cases + n_controls)
    ),
    params  = list(confidence = confidence, power = power,
                   Z_alpha = z_alpha, Z_beta = z_beta,
                   p1 = p1, p2 = p2, ratio = ratio, OR = or_val)
  )
}


# =============================================================================
# 6. Cohort Study
# =============================================================================
# Formula (Kelsey):
#   n_exposed = [(Z_α/2 √[(1+1/r)p̄(1-p̄)] + Z_β √[p1(1-p1)+p2(1-p2)/r])^2] / (p1-p2)^2
#
# Simplified version used here (equal groups):
#   n = (Z_α/2 + Z_β)^2 * [p1(1-p1) + p2(1-p2)] / (p1 - p2)^2
# =============================================================================
calc_cohort <- function(confidence, power, p1, p2, ratio = 1) {
  z_alpha <- get_z_value(confidence)
  z_beta  <- get_z_beta(power)
  
  # For unequal groups with ratio r
  p_bar <- (p1 + ratio * p2) / (1 + ratio)
  
  numerator   <- (z_alpha + z_beta)^2 * (p1 * (1 - p1) + p2 * (1 - p2) / ratio)
  denominator <- (p1 - p2)^2
  n_exposed   <- ceiling(numerator / denominator)
  n_unexposed <- ceiling(ratio * n_exposed)
  
  # Risk Ratio
  rr_val <- p1 / p2

  list(
    n       = n_exposed,
    n_exposed   = n_exposed,
    n_unexposed = n_unexposed,
    n_total     = n_exposed + n_unexposed,
    formula = "$$n_{exposed} = \\frac{(Z_{\\alpha/2}+Z_\\beta)^2 \\left[p_1(1-p_1)+\\frac{p_2(1-p_2)}{r}\\right]}{(p_1-p_2)^2}$$",
    steps   = c(
      sprintf("Step 1: Z_α/2 = %.4f, Z_β = %.4f", z_alpha, z_beta),
      sprintf("Step 2: Incidence in exposed p₁ = %.4f, in unexposed p₂ = %.4f", p1, p2),
      sprintf("Step 3: Unexposed-to-exposed ratio r = %d", ratio),
      sprintf("Step 4: Risk Ratio RR = p₁/p₂ = %.4f", rr_val),
      sprintf("Step 5: Numerator = (%.4f+%.4f)² × [%.4f×%.4f + %.4f×%.4f/%d] = %.4f",
              z_alpha, z_beta, p1, 1 - p1, p2, 1 - p2, ratio, numerator),
      sprintf("Step 6: Denominator = (%.4f − %.4f)² = %.6f", p1, p2, denominator),
      sprintf("Step 7: n_exposed = %.2f → %d", numerator / denominator, n_exposed),
      sprintf("Step 8: n_unexposed = %d × %d = %d", ratio, n_exposed, n_unexposed),
      sprintf("Step 9: Total sample = %d", n_exposed + n_unexposed)
    ),
    params  = list(confidence = confidence, power = power,
                   Z_alpha = z_alpha, Z_beta = z_beta,
                   p1 = p1, p2 = p2, ratio = ratio, RR = rr_val)
  )
}


# =============================================================================
# 7. Cluster Sampling Design
# =============================================================================
# First compute base n (single proportion), then adjust:
#   n_adj = n × DEFF
#
# Where:
#   DEFF = 1 + (m − 1) × ICC    (Design Effect)
#   m    = average cluster size
#   ICC  = intra-cluster correlation coefficient
# =============================================================================
calc_cluster_sampling <- function(confidence, p, d, deff = NULL,
                                  cluster_size = NULL, icc = NULL) {
  z <- get_z_value(confidence)
  n_base <- (z^2 * p * (1 - p)) / d^2

  # Compute DEFF from cluster_size and ICC if not directly provided
  if (is.null(deff) && !is.null(cluster_size) && !is.null(icc)) {
    deff <- 1 + (cluster_size - 1) * icc
  }
  if (is.null(deff)) deff <- 1.5  # sensible default

  n_adj <- ceiling(n_base * deff)
  n_clusters <- if (!is.null(cluster_size) && cluster_size > 0) {
    ceiling(n_adj / cluster_size)
  } else {
    NA
  }

  list(
    n       = ceiling(n_base),
    n_adj   = n_adj,
    deff    = deff,
    n_clusters = n_clusters,
    formula = "$$n_{adj} = n \\times DEFF = \\frac{Z^2 p(1-p)}{d^2} \\times DEFF$$",
    steps   = c(
      sprintf("Step 1: Z value for %.0f%% confidence = %.4f", confidence * 100, z),
      sprintf("Step 2: Base n = Z²×p×(1−p)/d² = %.4f²×%.4f×%.4f/%.4f² = %.2f",
              z, p, 1 - p, d, n_base),
      sprintf("Step 3: Design Effect (DEFF) = %.2f", deff),
      if (!is.null(icc) && !is.null(cluster_size))
        sprintf("   (Computed as 1 + (m−1)×ICC = 1 + (%d−1)×%.4f)", cluster_size, icc)
      else
        "   (User-specified DEFF)",
      sprintf("Step 4: Adjusted n = %.2f × %.2f = %.2f → %d", n_base, deff, n_base * deff, n_adj),
      if (!is.na(n_clusters))
        sprintf("Step 5: Number of clusters = ceil(%d / %d) = %d", n_adj, cluster_size, n_clusters)
      else
        "Step 5: Number of clusters not computed (cluster size not specified)"
    ),
    params  = list(confidence = confidence, Z = z, p = p, d = d,
                   deff = deff, cluster_size = cluster_size, icc = icc)
  )
}


# =============================================================================
# 8. Finite Population Correction
# =============================================================================
# Formula:  n_f = n / (1 + (n − 1) / N)
#
# Where:
#   n = sample size from infinite-population formula
#   N = total population size
# =============================================================================
calc_finite_correction <- function(n, N) {
  n_f <- n / (1 + (n - 1) / N)
  n_f <- ceiling(n_f)

  list(
    n       = n,
    n_f     = n_f,
    N       = N,
    formula = "$$n_f = \\frac{n}{1+\\frac{n-1}{N}}$$",
    steps   = c(
      sprintf("Step 1: Initial sample size n = %d", n),
      sprintf("Step 2: Total population N = %s", format(N, big.mark = ",")),
      sprintf("Step 3: Correction factor = 1 + (n−1)/N = 1 + %d/%s = %.6f",
              n - 1, format(N, big.mark = ","), 1 + (n - 1) / N),
      sprintf("Step 4: n_f = %d / %.6f = %.2f → %d", n, 1 + (n - 1) / N,
              n / (1 + (n - 1) / N), n_f)
    ),
    params  = list(n = n, N = N)
  )
}


# =============================================================================
# 9. Non-Response Adjustment
# =============================================================================
# Formula:  n_final = n / (1 − r)
#
# Where:
#   r = expected non-response rate (0 to 1)
# =============================================================================
calc_nonresponse_adj <- function(n, nonresponse_rate) {
  n_final <- ceiling(n / (1 - nonresponse_rate))
  
  list(
    n       = n,
    n_final = n_final,
    formula = "$$n_{final} = \\frac{n}{1 - r}$$",
    steps   = c(
      sprintf("Step 1: Initial sample size n = %d", n),
      sprintf("Step 2: Expected non-response rate r = %.2f (%.0f%%)",
              nonresponse_rate, nonresponse_rate * 100),
      sprintf("Step 3: n_final = %d / (1 − %.2f) = %d / %.2f = %.2f → %d",
              n, nonresponse_rate, n, 1 - nonresponse_rate,
              n / (1 - nonresponse_rate), n_final)
    ),
    params  = list(n = n, nonresponse_rate = nonresponse_rate)
  )
}


# =============================================================================
# 10. DHS-Style Survey Sample Size
# =============================================================================
# Combines: single proportion → cluster adjustment → finite pop → non-response
#   Step 1: n_base = Z² p(1-p) / d²
#   Step 2: n_cluster = n_base × DEFF
#   Step 3: n_finite  = n_cluster / (1 + (n_cluster-1)/N)  [if N provided]
#   Step 4: n_final   = n_finite / (1 - r)
# =============================================================================
calc_dhs_survey <- function(confidence, p, d, deff, N = NULL,
                            nonresponse_rate = 0.05, cluster_size = NULL,
                            num_indicators = 1) {
  z <- get_z_value(confidence)
  
  # Base sample
  n_base <- (z^2 * p * (1 - p)) / d^2
  
  # Cluster adjustment
  n_cluster <- n_base * deff
  
  # Finite population correction
  if (!is.null(N) && N > 0) {
    n_finite <- n_cluster / (1 + (n_cluster - 1) / N)
  } else {
    n_finite <- n_cluster
  }
  
  # Non-response
  n_final <- n_finite / (1 - nonresponse_rate)
  
  # Number of clusters
  n_clusters <- if (!is.null(cluster_size) && cluster_size > 0) {
    ceiling(ceiling(n_final) / cluster_size)
  } else {
    NA
  }

  list(
    n_base    = ceiling(n_base),
    n_cluster = ceiling(n_cluster),
    n_finite  = ceiling(n_finite),
    n_final   = ceiling(n_final),
    n_clusters = n_clusters,
    formula   = paste0(
      "$$n_{base} = \\frac{Z^2 p(1-p)}{d^2}$$\n\n",
      "$$n_{cluster} = n_{base} \\times DEFF$$\n\n",
      "$$n_{finite} = \\frac{n_{cluster}}{1+\\frac{n_{cluster}-1}{N}}$$\n\n",
      "$$n_{final} = \\frac{n_{finite}}{1-r}$$"
    ),
    steps     = c(
      sprintf("Step 1: Z = %.4f (%.0f%% confidence)", z, confidence * 100),
      sprintf("Step 2: Base n = %.4f² × %.4f × %.4f / %.4f² = %.2f → %d",
              z, p, 1 - p, d, n_base, ceiling(n_base)),
      sprintf("Step 3: Cluster-adjusted n = %d × %.2f = %.2f → %d",
              ceiling(n_base), deff, n_base * deff, ceiling(n_cluster)),
      if (!is.null(N) && N > 0)
        sprintf("Step 4: Finite pop correction (N=%s): %d / (1 + %d/%s) = %.2f → %d",
                format(N, big.mark = ","), ceiling(n_cluster),
                ceiling(n_cluster) - 1, format(N, big.mark = ","),
                n_finite, ceiling(n_finite))
      else
        "Step 4: No finite population correction applied",
      sprintf("Step 5: Non-response adjustment (r=%.0f%%): %d / %.2f = %.2f → %d",
              nonresponse_rate * 100, ceiling(n_finite), 1 - nonresponse_rate,
              n_finite / (1 - nonresponse_rate), ceiling(n_final)),
      if (!is.na(n_clusters))
        sprintf("Step 6: Number of clusters = ceil(%d / %d) = %d",
                ceiling(n_final), cluster_size, n_clusters)
      else
        "Step 6: Number of clusters = (cluster size not specified)"
    ),
    params    = list(confidence = confidence, Z = z, p = p, d = d,
                     deff = deff, N = N, nonresponse_rate = nonresponse_rate,
                     cluster_size = cluster_size)
  )
}


# =============================================================================
# 11. Power-Based Sample Size (for proportions, two-sided test)
# =============================================================================
# Given a desired power and effect size, compute the required n.
# Uses: n = (Z_α/2 + Z_β)^2 * [p0(1-p0)] / (p1 - p0)^2
#
# Where:
#   p0 = null hypothesis proportion
#   p1 = alternative hypothesis proportion (p0 + effect_size)
# =============================================================================
calc_power_based <- function(confidence, power, p0, effect_size) {
  z_alpha <- get_z_value(confidence)
  z_beta  <- get_z_beta(power)
  
  p1 <- p0 + effect_size
  
  numerator   <- (z_alpha + z_beta)^2 * p0 * (1 - p0)
  denominator <- effect_size^2
  n <- ceiling(numerator / denominator)

  list(
    n       = n,
    formula = "$$n = \\frac{(Z_{\\alpha/2}+Z_\\beta)^2 \\cdot p_0(1-p_0)}{\\delta^2}$$",
    steps   = c(
      sprintf("Step 1: Z_α/2 = %.4f (%.0f%% confidence)", z_alpha, confidence * 100),
      sprintf("Step 2: Z_β = %.4f (%.0f%% power)", z_beta, power * 100),
      sprintf("Step 3: Null proportion p₀ = %.4f", p0),
      sprintf("Step 4: Effect size δ = %.4f → alternative p₁ = %.4f", effect_size, p1),
      sprintf("Step 5: Numerator = (%.4f + %.4f)² × %.4f × %.4f = %.4f",
              z_alpha, z_beta, p0, 1 - p0, numerator),
      sprintf("Step 6: Denominator = %.4f² = %.6f", effect_size, denominator),
      sprintf("Step 7: n = %.4f / %.6f = %.2f → %d", numerator, denominator,
              numerator / denominator, n)
    ),
    params  = list(confidence = confidence, power = power,
                   Z_alpha = z_alpha, Z_beta = z_beta,
                   p0 = p0, effect_size = effect_size, p1 = p1)
  )
}
