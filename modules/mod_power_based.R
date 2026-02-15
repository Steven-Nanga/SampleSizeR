# =============================================================================
# Module: Power-Based Sample Size Calculation
# =============================================================================

mod_power_based_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(6,
        selectInput(ns("confidence"), label_with_tip("Significance Level (Confidence)", "confidence"),
                    choices = confidence_choices, selected = 0.95),
        selectInput(ns("power"), label_with_tip("Desired Power (1 − β)", "power"),
                    choices = power_choices, selected = 0.80),
        sliderInput(ns("p0"), label_with_tip("Null Proportion (p₀)", "proportion"),
                    min = 0.01, max = 0.99, value = 0.50, step = 0.01),
        sliderInput(ns("effect_size"), label_with_tip("Minimum Detectable Effect (δ)", "effect_size"),
                    min = 0.01, max = 0.40, value = 0.10, step = 0.01)
      ),
      column(6,
        h4("Adjustments (Optional)"),
        numericInput(ns("pop_size"), label_with_tip("Population Size (N)", "pop_size"),
                     value = NA, min = 1, step = 100),
        sliderInput(ns("nonresponse"), label_with_tip("Non-Response Rate", "nonresponse"),
                    min = 0, max = 0.50, value = 0, step = 0.01),
        hr(),
        wellPanel(
          style = "background-color: #f8f9fa;",
          h5("Alternative Proportion"),
          textOutput(ns("p1_display"))
        )
      )
    )
  )
}

mod_power_based_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    output$p1_display <- renderText({
      req(input$p0, input$effect_size)
      p1 <- input$p0 + input$effect_size
      if (p1 > 1 || p1 < 0) return("Effect size too large for given p₀")
      sprintf("p₁ = p₀ + δ = %.3f + %.3f = %.3f", input$p0, input$effect_size, p1)
    })
    
    result <- reactive({
      req(input$confidence, input$power, input$p0, input$effect_size)
      
      v1 <- validate_proportion(input$p0, "Null proportion")
      if (!isTRUE(v1)) { showNotification(v1, type = "error"); req(FALSE) }
      
      p1 <- input$p0 + input$effect_size
      if (p1 >= 1 || p1 <= 0) {
        showNotification("Effect size + p₀ must be between 0 and 1.", type = "error")
        req(FALSE)
      }
      
      conf  <- as.numeric(input$confidence)
      power <- as.numeric(input$power)
      res   <- calc_power_based(conf, power, input$p0, input$effect_size)
      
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
        design     = "Power-Based Calculation",
        subtitle   = sprintf("Power = %.0f%%, Effect = %.3f", power * 100, input$effect_size)
      )
    })
    
    sensitivity <- reactive({
      req(input$confidence, input$power, input$p0, input$effect_size)
      conf  <- as.numeric(input$confidence)
      power <- as.numeric(input$power)
      
      # Vary effect size
      eff_range <- seq(0.02, 0.30, by = 0.01)
      sens_eff  <- data.frame(param_value = eff_range, sample_size = NA_real_)
      for (i in seq_along(eff_range)) {
        if (input$p0 + eff_range[i] < 1) {
          tryCatch({
            res <- calc_power_based(conf, power, input$p0, eff_range[i])
            sens_eff$sample_size[i] <- res$n
          }, error = function(e) {})
        }
      }
      sens_eff$parameter <- "Effect Size (δ)"
      
      # Vary power
      pwr_range <- seq(0.50, 0.99, by = 0.01)
      sens_pwr  <- generate_sensitivity_data(
        calc_power_based, "power", pwr_range,
        list(confidence = conf, p0 = input$p0, effect_size = input$effect_size)
      )
      sens_pwr$parameter <- "Power"
      
      list(sens_p = sens_eff, sens_d = sens_pwr)
    })
    
    list(result = result, sensitivity = sensitivity)
  })
}
