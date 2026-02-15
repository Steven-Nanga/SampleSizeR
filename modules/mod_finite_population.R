# =============================================================================
# Module: Finite Population Correction
# =============================================================================

mod_finite_population_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(6,
        h4("Base Sample Size Calculation"),
        selectInput(ns("base_method"), "Base calculation method:",
                    choices = c("Single Proportion" = "proportion",
                                "Mean Estimation"   = "mean",
                                "Enter n directly"  = "direct")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'proportion'", ns("base_method")),
          selectInput(ns("confidence"), label_with_tip("Confidence Level", "confidence"),
                      choices = confidence_choices, selected = 0.95),
          sliderInput(ns("p"), label_with_tip("Expected Proportion (p)", "proportion"),
                      min = 0.01, max = 0.99, value = 0.50, step = 0.01),
          numericInput(ns("d"), label_with_tip("Margin of Error (d)", "margin"),
                       value = 0.05, min = 0.001, max = 0.50, step = 0.005)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'mean'", ns("base_method")),
          selectInput(ns("confidence_mean"), label_with_tip("Confidence Level", "confidence"),
                      choices = confidence_choices, selected = 0.95),
          numericInput(ns("sigma"), label_with_tip("Standard Deviation (σ)", "sigma"),
                       value = 10, min = 0.01, step = 0.5),
          numericInput(ns("d_mean"), label_with_tip("Margin of Error (d)", "margin"),
                       value = 2, min = 0.01, step = 0.1)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'direct'", ns("base_method")),
          numericInput(ns("n_direct"), "Initial sample size (n):",
                       value = 384, min = 1, step = 1)
        )
      ),
      column(6,
        h4("Population Parameters"),
        numericInput(ns("pop_size"), label_with_tip("Population Size (N)", "pop_size"),
                     value = 10000, min = 2, step = 100),
        sliderInput(ns("nonresponse"), label_with_tip("Non-Response Rate", "nonresponse"),
                    min = 0, max = 0.50, value = 0, step = 0.01),
        hr(),
        wellPanel(
          style = "background-color: #f8f9fa;",
          h5("Sampling Fraction"),
          textOutput(ns("frac_display"))
        )
      )
    )
  )
}

mod_finite_population_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # Compute base n
    base_n <- reactive({
      if (input$base_method == "proportion") {
        req(input$confidence, input$p, input$d)
        conf <- as.numeric(input$confidence)
        res <- calc_single_proportion(conf, input$p, input$d)
        res$n
      } else if (input$base_method == "mean") {
        req(input$confidence_mean, input$sigma, input$d_mean)
        conf <- as.numeric(input$confidence_mean)
        res <- calc_mean_estimation(conf, input$sigma, input$d_mean)
        res$n
      } else {
        req(input$n_direct)
        input$n_direct
      }
    })
    
    output$frac_display <- renderText({
      req(base_n(), input$pop_size)
      frac <- base_n() / input$pop_size
      sprintf("n/N = %d / %s = %.4f (%.2f%%)",
              base_n(), format_n(input$pop_size), frac, frac * 100)
    })
    
    result <- reactive({
      req(base_n(), input$pop_size)
      v1 <- validate_positive(input$pop_size, "Population size")
      if (!isTRUE(v1)) { showNotification(v1, type = "error"); req(FALSE) }
      
      res <- calc_finite_correction(base_n(), input$pop_size)
      
      n_current <- res$n_f
      extra_steps <- c()
      
      if (input$nonresponse > 0) {
        nr <- calc_nonresponse_adj(n_current, input$nonresponse)
        n_current <- nr$n_final
        extra_steps <- c(extra_steps,
          sprintf("Step A: Non-response adj (r=%.0f%%): n_final = %d",
                  input$nonresponse * 100, n_current))
      }
      
      list(
        base       = res,
        n_adjusted = n_current,
        extra_steps = extra_steps,
        design     = "Finite Population Correction",
        subtitle   = sprintf("N = %s", format_n(input$pop_size)),
        note       = sprintf("Base n = %s → Corrected n = %s → Final n = %s",
                             format_n(res$n), format_n(res$n_f), format_n(n_current))
      )
    })
    
    sensitivity <- reactive({
      req(base_n())
      n <- base_n()
      
      # Vary population size
      pop_range <- c(500, 1000, 2000, 5000, 10000, 20000, 50000, 100000, 500000, 1000000)
      sens_pop  <- data.frame(param_value = pop_range, sample_size = NA_real_)
      for (i in seq_along(pop_range)) {
        tryCatch({
          res <- calc_finite_correction(n, pop_range[i])
          sens_pop$sample_size[i] <- res$n_f
        }, error = function(e) {})
      }
      sens_pop$parameter <- "Population Size (N)"
      
      # Vary base n
      n_range <- seq(50, 2000, by = 50)
      N_val   <- if (!is.null(input$pop_size) && !is.na(input$pop_size)) input$pop_size else 10000
      sens_n  <- data.frame(param_value = n_range, sample_size = NA_real_)
      for (i in seq_along(n_range)) {
        tryCatch({
          res <- calc_finite_correction(n_range[i], N_val)
          sens_n$sample_size[i] <- res$n_f
        }, error = function(e) {})
      }
      sens_n$parameter <- "Base Sample Size (n)"
      
      list(sens_p = sens_pop, sens_d = sens_n)
    })
    
    list(result = result, sensitivity = sensitivity)
  })
}
