# =============================================================================
# SampleSizeR – Global Configuration (v2 – Enhanced)
# =============================================================================
# Loads all required packages, sources helper functions and Shiny modules.
# This file is executed once when the app starts.
# =============================================================================

# ---- Required Packages ------------------------------------------------------
library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(DT)
library(scales)

# ---- Null-coalescing operator (if not available) ----------------------------
if (!exists("%||%")) {
  `%||%` <- function(a, b) if (!is.null(a)) a else b
}

# ---- Source Helpers ----------------------------------------------------------
source("helpers/formulas.R")
source("helpers/utils.R")

# ---- Source Modules ----------------------------------------------------------
source("modules/mod_single_proportion.R")
source("modules/mod_two_proportions.R")
source("modules/mod_mean_estimation.R")
source("modules/mod_two_means.R")
source("modules/mod_case_control.R")
source("modules/mod_cohort.R")
source("modules/mod_cluster_sampling.R")
source("modules/mod_finite_population.R")
source("modules/mod_dhs_survey.R")
source("modules/mod_power_based.R")

# ---- App metadata ------------------------------------------------------------
APP_TITLE   <- "SampleSizeR"
APP_VERSION <- "2.0.0"

# ---- Study design registry --------------------------------------------------
# Central registry mapping design IDs to labels, icons, and module functions.
# Adding a new design here auto-creates: sidebar entry, tab, value boxes,
# sensitivity plots, parameter table, export buttons, history logging.
design_registry <- list(
  single_prop = list(
    label    = "Single Proportion",
    desc     = "Cross-Sectional Study",
    icon     = "percentage",
    ui_func  = mod_single_proportion_ui,
    srv_func = mod_single_proportion_server
  ),
  two_prop = list(
    label    = "Two Proportions",
    desc     = "Comparative Study",
    icon     = "not-equal",
    ui_func  = mod_two_proportions_ui,
    srv_func = mod_two_proportions_server
  ),
  mean_est = list(
    label    = "Mean Estimation",
    desc     = "Descriptive Study",
    icon     = "calculator",
    ui_func  = mod_mean_estimation_ui,
    srv_func = mod_mean_estimation_server
  ),
  two_means = list(
    label    = "Two Means",
    desc     = "Comparative Study",
    icon     = "balance-scale",
    ui_func  = mod_two_means_ui,
    srv_func = mod_two_means_server
  ),
  case_control = list(
    label    = "Case-Control",
    desc     = "Case-Control Study",
    icon     = "users",
    ui_func  = mod_case_control_ui,
    srv_func = mod_case_control_server
  ),
  cohort = list(
    label    = "Cohort Study",
    desc     = "Prospective Cohort",
    icon     = "chart-line",
    ui_func  = mod_cohort_ui,
    srv_func = mod_cohort_server
  ),
  cluster = list(
    label    = "Cluster Sampling",
    desc     = "Complex Survey Design",
    icon     = "project-diagram",
    ui_func  = mod_cluster_sampling_ui,
    srv_func = mod_cluster_sampling_server
  ),
  finite_pop = list(
    label    = "Finite Population",
    desc     = "Population Correction",
    icon     = "compress-arrows-alt",
    ui_func  = mod_finite_population_ui,
    srv_func = mod_finite_population_server
  ),
  dhs_survey = list(
    label    = "DHS Survey",
    desc     = "DHS/MICS-Style Survey",
    icon     = "globe-africa",
    ui_func  = mod_dhs_survey_ui,
    srv_func = mod_dhs_survey_server
  ),
  power_based = list(
    label    = "Power-Based",
    desc     = "Power Analysis",
    icon     = "bolt",
    ui_func  = mod_power_based_ui,
    srv_func = mod_power_based_server
  )
)
