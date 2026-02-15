# =============================================================================
# Module: DHS-Style Survey Sample Size
# =============================================================================
# Combines: single proportion → cluster → finite pop → non-response
# This is the comprehensive survey-design calculator typical of DHS/MICS surveys.
# =============================================================================

mod_dhs_survey_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(6,
        h4(icon("globe"), " Survey Parameters"),
        selectInput(ns("confidence"), label_with_tip("Confidence Level", "confidence"),
                    choices = confidence_choices, selected = 0.95),
        sliderInput(ns("p"), label_with_tip("Key Indicator Proportion (p)", "proportion"),
                    min = 0.01, max = 0.99, value = 0.50, step = 0.01),
        numericInput(ns("d"), label_with_tip("Margin of Error (d)", "margin"),
                     value = 0.05, min = 0.001, max = 0.30, step = 0.005),
        numericInput(ns("deff"), label_with_tip("Design Effect (DEFF)", "deff"),
                     value = 1.5, min = 1, max = 10, step = 0.1),
        helpText("Typical DHS DEFF range: 1.0 – 3.0. Use 1.5 as a common default.")
      ),
      column(6,
        h4(icon("users"), " Population & Logistics"),
        numericInput(ns("pop_size"), label_with_tip("Total Population (N)", "pop_size"),
                     value = NA, min = 1, step = 1000),
        helpText("Leave blank for infinite population assumption."),
        numericInput(ns("cluster_size"), label_with_tip("Households per Cluster", "cluster_size"),
                     value = 25, min = 5, max = 100, step = 1),
        sliderInput(ns("nonresponse"), label_with_tip("Non-Response Rate", "nonresponse"),
                    min = 0, max = 0.40, value = 0.05, step = 0.01),
        numericInput(ns("num_domains"), "Number of Estimation Domains (strata):",
                     value = 1, min = 1, max = 50, step = 1),
        helpText("If estimates are needed for sub-groups (e.g., regions), multiply by domains.")
      )
    ),
    fluidRow(
      column(12,
        wellPanel(
          style = "background-color: #eef6ff; border-left: 4px solid #2196F3;",
          h5(icon("info-circle"), " DHS Survey Notes"),
          tags$ul(
            tags$li("DHS surveys typically use two-stage cluster sampling with PPS selection."),
            tags$li("The DEFF accounts for the homogeneity within clusters."),
            tags$li("For multiple indicators, use the indicator with the largest expected sample size."),
            tags$li("Domain-level estimation multiplies the required sample by the number of domains.")
          )
        )
      )
    )
  )
}

mod_dhs_survey_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    result <- reactive({
      req(input$confidence, input$p, input$d, input$deff)
      
      v1 <- validate_proportion(input$p, "Proportion")
      v2 <- validate_positive(input$d, "Margin of error")
      v3 <- validate_positive(input$deff, "DEFF")
      if (!isTRUE(v1)) { showNotification(v1, type = "error"); req(FALSE) }
      if (!isTRUE(v2)) { showNotification(v2, type = "error"); req(FALSE) }
      if (!isTRUE(v3)) { showNotification(v3, type = "error"); req(FALSE) }
      
      conf   <- as.numeric(input$confidence)
      N_val  <- if (!is.na(input$pop_size) && input$pop_size > 0) input$pop_size else NULL
      cs_val <- if (!is.na(input$cluster_size) && input$cluster_size > 0) input$cluster_size else NULL
      
      res <- calc_dhs_survey(
        confidence      = conf,
        p               = input$p,
        d               = input$d,
        deff            = input$deff,
        N               = N_val,
        nonresponse_rate = input$nonresponse,
        cluster_size    = cs_val
      )
      
      n_final <- res$n_final
      extra_steps <- c()
      
      # Domain multiplication
      num_domains <- max(1, input$num_domains)
      if (num_domains > 1) {
        n_total_domain <- n_final * num_domains
        clusters_domain <- if (!is.null(cs_val)) ceiling(n_total_domain / cs_val) else NA
        extra_steps <- c(extra_steps,
          sprintf("Step D: Domain estimation (%d domains): %d × %d = %s total",
                  num_domains, n_final, num_domains, format_n(n_total_domain)),
          if (!is.na(clusters_domain))
            sprintf("Step E: Total clusters across domains = %d", clusters_domain)
          else NULL
        )
        n_final <- n_total_domain
      }
      
      list(
        base       = res,
        n_adjusted = n_final,
        extra_steps = extra_steps,
        design     = "DHS-Style Survey",
        subtitle   = "Multi-Stage Cluster Survey Design",
        note       = sprintf(
          "Base = %s | +DEFF = %s | +FPC = %s | +NR = %s | Final = %s",
          format_n(res$n_base), format_n(res$n_cluster),
          format_n(res$n_finite), format_n(res$n_final), format_n(n_final)
        ),
        n_clusters = if (!is.na(res$n_clusters)) {
          if (num_domains > 1) ceiling(n_final / cs_val) else res$n_clusters
        } else NA
      )
    })
    
    sensitivity <- reactive({
      req(input$confidence, input$p, input$d, input$deff)
      conf <- as.numeric(input$confidence)
      N_val <- if (!is.na(input$pop_size) && input$pop_size > 0) input$pop_size else NULL
      
      # Vary DEFF
      deff_range <- seq(1.0, 4.0, by = 0.1)
      sens_deff  <- data.frame(param_value = deff_range, sample_size = NA_real_)
      for (i in seq_along(deff_range)) {
        tryCatch({
          res <- calc_dhs_survey(conf, input$p, input$d, deff_range[i],
                                 N_val, input$nonresponse)
          sens_deff$sample_size[i] <- res$n_final
        }, error = function(e) {})
      }
      sens_deff$parameter <- "Design Effect (DEFF)"
      
      # Vary proportion
      p_range <- seq(0.05, 0.95, by = 0.05)
      sens_p  <- data.frame(param_value = p_range, sample_size = NA_real_)
      for (i in seq_along(p_range)) {
        tryCatch({
          res <- calc_dhs_survey(conf, p_range[i], input$d, input$deff,
                                 N_val, input$nonresponse)
          sens_p$sample_size[i] <- res$n_final
        }, error = function(e) {})
      }
      sens_p$parameter <- "Proportion (p)"
      
      list(sens_p = sens_p, sens_d = sens_deff)
    })
    
    list(result = result, sensitivity = sensitivity)
  })
}
