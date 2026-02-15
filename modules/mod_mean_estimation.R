# =============================================================================
# Module: Mean Estimation (Single Mean)
# =============================================================================

mod_mean_estimation_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(6,
        selectInput(ns("confidence"), label_with_tip("Confidence Level", "confidence"),
                    choices = confidence_choices, selected = 0.95),
        numericInput(ns("sigma"), label_with_tip("Standard Deviation (σ)", "sigma"),
                     value = 10, min = 0.01, step = 0.5),
        numericInput(ns("d"), label_with_tip("Margin of Error (d)", "margin"),
                     value = 2, min = 0.01, step = 0.1)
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

mod_mean_estimation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    result <- reactive({
      req(input$confidence, input$sigma, input$d)
      
      v1 <- validate_positive(input$sigma, "Standard deviation")
      v2 <- validate_positive(input$d, "Margin of error")
      if (!isTRUE(v1)) { showNotification(v1, type = "error"); req(FALSE) }
      if (!isTRUE(v2)) { showNotification(v2, type = "error"); req(FALSE) }
      
      conf <- as.numeric(input$confidence)
      res  <- calc_mean_estimation(conf, input$sigma, input$d)
      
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
          sprintf("Step B: Non-response adj: n_final = %d", n_current))
      }
      
      list(
        base       = res,
        n_adjusted = n_current,
        extra_steps = extra_steps,
        design     = "Mean Estimation",
        subtitle   = "Single Mean – Descriptive Study"
      )
    })
    
    sensitivity <- reactive({
      req(input$confidence, input$sigma, input$d)
      conf <- as.numeric(input$confidence)
      
      # Vary sigma
      sigma_range <- seq(1, 30, by = 0.5)
      sens_s <- generate_sensitivity_data(
        calc_mean_estimation, "sigma", sigma_range,
        list(confidence = conf, d = input$d)
      )
      sens_s$parameter <- "Std Deviation (σ)"
      
      # Vary margin
      d_range <- seq(0.5, 10, by = 0.25)
      sens_d  <- generate_sensitivity_data(
        calc_mean_estimation, "d", d_range,
        list(confidence = conf, sigma = input$sigma)
      )
      sens_d$parameter <- "Margin of Error (d)"
      
      list(sens_p = sens_s, sens_d = sens_d)
    })
    
    list(result = result, sensitivity = sensitivity)
  })
}
