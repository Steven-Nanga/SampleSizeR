# =============================================================================
# Module: Single Population Proportion (Cross-Sectional Study)
# =============================================================================

mod_single_proportion_ui <- function(id) {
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
        h4("Adjustments (Optional)"),
        numericInput(ns("pop_size"), label_with_tip("Population Size (N)", "pop_size"),
                     value = NA, min = 1, step = 100),
        sliderInput(ns("nonresponse"), label_with_tip("Non-Response Rate", "nonresponse"),
                    min = 0, max = 0.50, value = 0, step = 0.01)
      )
    )
  )
}

mod_single_proportion_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    result <- reactive({
      req(input$confidence, input$p, input$d)
      
      # Validate
      v1 <- validate_proportion(input$p, "Proportion")
      v2 <- validate_positive(input$d, "Margin of error")
      if (!isTRUE(v1)) { showNotification(v1, type = "error"); req(FALSE) }
      if (!isTRUE(v2)) { showNotification(v2, type = "error"); req(FALSE) }
      
      conf <- as.numeric(input$confidence)
      res  <- calc_single_proportion(conf, input$p, input$d)
      
      # Apply adjustments
      n_current <- res$n
      extra_steps <- c()
      
      # Finite population correction
      if (!is.na(input$pop_size) && input$pop_size > 0) {
        fpc <- calc_finite_correction(n_current, input$pop_size)
        n_current <- fpc$n_f
        extra_steps <- c(extra_steps,
          sprintf("Step A: Finite pop correction (N=%s): n_f = %d",
                  format_n(input$pop_size), n_current))
      }
      
      # Non-response adjustment
      if (input$nonresponse > 0) {
        nr <- calc_nonresponse_adj(n_current, input$nonresponse)
        n_current <- nr$n_final
        extra_steps <- c(extra_steps,
          sprintf("Step B: Non-response adj (r=%.0f%%): n_final = %d",
                  input$nonresponse * 100, n_current))
      }
      
      list(
        base       = res,
        n_adjusted = n_current,
        extra_steps = extra_steps,
        design     = "Single Population Proportion",
        subtitle   = "Cross-Sectional Study"
      )
    })
    
    # Sensitivity data
    sensitivity <- reactive({
      req(input$confidence, input$p, input$d)
      conf <- as.numeric(input$confidence)
      
      # Vary proportion
      p_range <- seq(0.05, 0.95, by = 0.05)
      sens_p  <- generate_sensitivity_data(
        calc_single_proportion, "p", p_range,
        list(confidence = conf, d = input$d)
      )
      sens_p$parameter <- "Proportion (p)"
      
      # Vary margin of error
      d_range <- seq(0.01, 0.15, by = 0.005)
      sens_d  <- generate_sensitivity_data(
        calc_single_proportion, "d", d_range,
        list(confidence = conf, p = input$p)
      )
      sens_d$parameter <- "Margin of Error (d)"
      
      list(sens_p = sens_p, sens_d = sens_d)
    })
    
    list(result = result, sensitivity = sensitivity)
  })
}
