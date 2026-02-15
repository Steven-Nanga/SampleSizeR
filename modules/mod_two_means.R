# =============================================================================
# Module: Two Means Comparison (Independent Samples)
# =============================================================================

mod_two_means_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(6,
        selectInput(ns("confidence"), label_with_tip("Confidence Level", "confidence"),
                    choices = confidence_choices, selected = 0.95),
        selectInput(ns("power"), label_with_tip("Power (1 − β)", "power"),
                    choices = power_choices, selected = 0.80),
        numericInput(ns("sigma"), label_with_tip("Common Std Deviation (σ)", "sigma"),
                     value = 10, min = 0.01, step = 0.5)
      ),
      column(6,
        numericInput(ns("mu1"), label_with_tip("Mean in Group 1 (μ₁)", "mu1"),
                     value = 50, step = 1),
        numericInput(ns("mu2"), label_with_tip("Mean in Group 2 (μ₂)", "mu2"),
                     value = 45, step = 1),
        sliderInput(ns("nonresponse"), label_with_tip("Non-Response Rate", "nonresponse"),
                    min = 0, max = 0.50, value = 0, step = 0.01)
      )
    )
  )
}

mod_two_means_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    result <- reactive({
      req(input$confidence, input$power, input$sigma, input$mu1, input$mu2)
      
      v1 <- validate_positive(input$sigma, "Standard deviation")
      if (!isTRUE(v1)) { showNotification(v1, type = "error"); req(FALSE) }
      if (input$mu1 == input$mu2) {
        showNotification("μ₁ and μ₂ must differ.", type = "error"); req(FALSE)
      }
      
      conf  <- as.numeric(input$confidence)
      power <- as.numeric(input$power)
      res   <- calc_two_means(conf, power, input$sigma, input$mu1, input$mu2)
      
      n_current <- res$n
      extra_steps <- c()
      
      if (input$nonresponse > 0) {
        nr <- calc_nonresponse_adj(n_current, input$nonresponse)
        n_current <- nr$n_final
        extra_steps <- c(extra_steps,
          sprintf("Step A: Non-response adj: n_final = %d (per group)", n_current))
      }
      
      list(
        base       = res,
        n_adjusted = n_current,
        extra_steps = extra_steps,
        design     = "Two Means Comparison",
        subtitle   = "Independent Samples",
        note       = sprintf("Total sample = %s (both groups)", format_n(n_current * 2))
      )
    })
    
    sensitivity <- reactive({
      req(input$confidence, input$power, input$sigma, input$mu1, input$mu2)
      conf  <- as.numeric(input$confidence)
      power <- as.numeric(input$power)
      
      # Vary difference
      delta_range <- seq(1, 20, by = 0.5)
      sens_delta  <- data.frame(param_value = delta_range, sample_size = NA_real_)
      for (i in seq_along(delta_range)) {
        tryCatch({
          res <- calc_two_means(conf, power, input$sigma, input$mu1,
                                input$mu1 - delta_range[i])
          sens_delta$sample_size[i] <- res$n
        }, error = function(e) {})
      }
      sens_delta$parameter <- "Mean Difference (μ₁−μ₂)"
      
      # Vary sigma
      sigma_range <- seq(1, 30, by = 0.5)
      sens_sig    <- generate_sensitivity_data(
        calc_two_means, "sigma", sigma_range,
        list(confidence = conf, power = power, mu1 = input$mu1, mu2 = input$mu2)
      )
      sens_sig$parameter <- "Std Deviation (σ)"
      
      list(sens_p = sens_delta, sens_d = sens_sig)
    })
    
    list(result = result, sensitivity = sensitivity)
  })
}
