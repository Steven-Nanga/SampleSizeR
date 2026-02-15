# =============================================================================
# Module: Two Proportion Comparison (Comparative Study)
# =============================================================================

mod_two_proportions_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(6,
        selectInput(ns("confidence"), label_with_tip("Confidence Level", "confidence"),
                    choices = confidence_choices, selected = 0.95),
        selectInput(ns("power"), label_with_tip("Power (1 − β)", "power"),
                    choices = power_choices, selected = 0.80),
        sliderInput(ns("p1"), label_with_tip("Proportion in Group 1 (p₁)", "p1"),
                    min = 0.01, max = 0.99, value = 0.50, step = 0.01),
        sliderInput(ns("p2"), label_with_tip("Proportion in Group 2 (p₂)", "p2"),
                    min = 0.01, max = 0.99, value = 0.30, step = 0.01)
      ),
      column(6,
        h4("Adjustments (Optional)"),
        numericInput(ns("pop_size"), label_with_tip("Population Size (N)", "pop_size"),
                     value = NA, min = 1, step = 100),
        sliderInput(ns("nonresponse"), label_with_tip("Non-Response Rate", "nonresponse"),
                    min = 0, max = 0.50, value = 0, step = 0.01)
      )
    )
  )
}

mod_two_proportions_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    result <- reactive({
      req(input$confidence, input$power, input$p1, input$p2)
      
      v1 <- validate_proportion(input$p1, "Proportion 1")
      v2 <- validate_proportion(input$p2, "Proportion 2")
      if (!isTRUE(v1)) { showNotification(v1, type = "error"); req(FALSE) }
      if (!isTRUE(v2)) { showNotification(v2, type = "error"); req(FALSE) }
      if (input$p1 == input$p2) {
        showNotification("p₁ and p₂ must differ.", type = "error"); req(FALSE)
      }
      
      conf  <- as.numeric(input$confidence)
      power <- as.numeric(input$power)
      res   <- calc_two_proportions(conf, power, input$p1, input$p2)
      
      n_current <- res$n
      extra_steps <- c()
      
      if (!is.na(input$pop_size) && input$pop_size > 0) {
        fpc <- calc_finite_correction(n_current, input$pop_size)
        n_current <- fpc$n_f
        extra_steps <- c(extra_steps,
          sprintf("Step A: Finite pop correction: n_f = %d", n_current))
      }
      if (input$nonresponse > 0) {
        nr <- calc_nonresponse_adj(n_current, input$nonresponse)
        n_current <- nr$n_final
        extra_steps <- c(extra_steps,
          sprintf("Step B: Non-response adj: n_final = %d (per group)", n_current))
      }
      
      list(
        base       = res,
        n_adjusted = n_current,
        extra_steps = extra_steps,
        design     = "Two Proportion Comparison",
        subtitle   = "Comparative / RCT Study",
        note       = sprintf("Total sample = %s (both groups)", format_n(n_current * 2))
      )
    })
    
    sensitivity <- reactive({
      req(input$confidence, input$power, input$p1, input$p2)
      conf  <- as.numeric(input$confidence)
      power <- as.numeric(input$power)
      
      # Vary the difference (p1 - p2)
      diffs  <- seq(0.05, 0.40, by = 0.01)
      sens_d <- data.frame(param_value = diffs, sample_size = NA_real_)
      for (i in seq_along(diffs)) {
        p2_temp <- max(0.01, input$p1 - diffs[i])
        tryCatch({
          res <- calc_two_proportions(conf, power, input$p1, p2_temp)
          sens_d$sample_size[i] <- res$n
        }, error = function(e) {})
      }
      sens_d$parameter <- "Difference (p₁ − p₂)"
      
      # Vary power
      pwr_range <- seq(0.50, 0.99, by = 0.01)
      sens_pwr  <- generate_sensitivity_data(
        calc_two_proportions, "power", pwr_range,
        list(confidence = conf, p1 = input$p1, p2 = input$p2)
      )
      sens_pwr$parameter <- "Power"
      
      list(sens_p = sens_d, sens_d = sens_pwr)
    })
    
    list(result = result, sensitivity = sensitivity)
  })
}
