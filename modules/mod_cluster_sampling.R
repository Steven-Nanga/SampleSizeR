# =============================================================================
# Module: Cluster Sampling Design
# =============================================================================

mod_cluster_sampling_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(6,
        selectInput(ns("confidence"), label_with_tip("Confidence Level", "confidence"),
                    choices = confidence_choices, selected = 0.95),
        sliderInput(ns("p"), label_with_tip("Expected Proportion (p)", "proportion"),
                    min = 0.01, max = 0.99, value = 0.50, step = 0.01),
        numericInput(ns("d"), label_with_tip("Margin of Error (d)", "margin"),
                     value = 0.05, min = 0.001, max = 0.50, step = 0.005)
      ),
      column(6,
        h4("Cluster Parameters"),
        radioButtons(ns("deff_method"), "Design Effect Input Method:",
                     choices = c("Specify DEFF directly" = "direct",
                                 "Compute from ICC & cluster size" = "compute"),
                     selected = "direct"),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'direct'", ns("deff_method")),
          numericInput(ns("deff"), label_with_tip("Design Effect (DEFF)", "deff"),
                       value = 1.5, min = 1, max = 10, step = 0.1)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'compute'", ns("deff_method")),
          numericInput(ns("cluster_size"), label_with_tip("Avg. Cluster Size (m)", "cluster_size"),
                       value = 30, min = 2, max = 500, step = 1),
          sliderInput(ns("icc"), label_with_tip("Intra-Cluster Correlation (ICC)", "icc"),
                      min = 0.001, max = 0.50, value = 0.05, step = 0.001)
        ),
        numericInput(ns("cluster_size_alloc"), 
                     label_with_tip("Cluster Size for Allocation", "cluster_size"),
                     value = 30, min = 2, max = 500, step = 1),
        sliderInput(ns("nonresponse"), label_with_tip("Non-Response Rate", "nonresponse"),
                    min = 0, max = 0.50, value = 0.05, step = 0.01)
      )
    )
  )
}

mod_cluster_sampling_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    result <- reactive({
      req(input$confidence, input$p, input$d, input$deff_method)
      
      v1 <- validate_proportion(input$p, "Proportion")
      v2 <- validate_positive(input$d, "Margin of error")
      if (!isTRUE(v1)) { showNotification(v1, type = "error"); req(FALSE) }
      if (!isTRUE(v2)) { showNotification(v2, type = "error"); req(FALSE) }
      
      conf <- as.numeric(input$confidence)
      
      if (input$deff_method == "direct") {
        req(input$deff)
        res <- calc_cluster_sampling(conf, input$p, input$d,
                                     deff = input$deff,
                                     cluster_size = input$cluster_size_alloc)
      } else {
        req(input$cluster_size, input$icc)
        res <- calc_cluster_sampling(conf, input$p, input$d,
                                     cluster_size = input$cluster_size,
                                     icc = input$icc)
        # Update cluster_size for allocation if using computed DEFF
        res$n_clusters <- ceiling(res$n_adj / input$cluster_size_alloc)
      }
      
      n_current <- res$n_adj
      extra_steps <- c()
      
      if (input$nonresponse > 0) {
        nr <- calc_nonresponse_adj(n_current, input$nonresponse)
        n_current <- nr$n_final
        extra_steps <- c(extra_steps,
          sprintf("Step A: Non-response adj (r=%.0f%%): n_final = %d",
                  input$nonresponse * 100, n_current))
        # Recalculate clusters
        if (!is.null(input$cluster_size_alloc) && input$cluster_size_alloc > 0) {
          n_clusters_adj <- ceiling(n_current / input$cluster_size_alloc)
          extra_steps <- c(extra_steps,
            sprintf("Step B: Adjusted clusters = ceil(%d / %d) = %d",
                    n_current, input$cluster_size_alloc, n_clusters_adj))
        }
      }
      
      list(
        base       = res,
        n_adjusted = n_current,
        extra_steps = extra_steps,
        design     = "Cluster Sampling Design",
        subtitle   = sprintf("DEFF = %.2f", res$deff),
        note       = sprintf("Base n = %s | Cluster-adjusted n = %s | Final n = %s",
                             format_n(res$n), format_n(res$n_adj), format_n(n_current))
      )
    })
    
    sensitivity <- reactive({
      req(input$confidence, input$p, input$d)
      conf <- as.numeric(input$confidence)
      
      # Vary DEFF
      deff_range <- seq(1.0, 5.0, by = 0.1)
      sens_deff  <- generate_sensitivity_data(
        calc_cluster_sampling, "deff", deff_range,
        list(confidence = conf, p = input$p, d = input$d, cluster_size = NULL, icc = NULL)
      )
      sens_deff$parameter <- "Design Effect (DEFF)"
      
      # Vary proportion
      p_range <- seq(0.05, 0.95, by = 0.05)
      sens_p  <- data.frame(param_value = p_range, sample_size = NA_real_)
      for (i in seq_along(p_range)) {
        tryCatch({
          deff_val <- if (input$deff_method == "direct") input$deff else {
            1 + (input$cluster_size - 1) * input$icc
          }
          res <- calc_cluster_sampling(conf, p_range[i], input$d, deff = deff_val)
          sens_p$sample_size[i] <- res$n_adj
        }, error = function(e) {})
      }
      sens_p$parameter <- "Proportion (p)"
      
      list(sens_p = sens_p, sens_d = sens_deff)
    })
    
    list(result = result, sensitivity = sensitivity)
  })
}
