# =============================================================================
# Module: Case-Control Study
# =============================================================================

mod_case_control_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(6,
        selectInput(ns("confidence"), label_with_tip("Confidence Level", "confidence"),
                    choices = confidence_choices, selected = 0.95),
        selectInput(ns("power"), label_with_tip("Power (1 − β)", "power"),
                    choices = power_choices, selected = 0.80),
        sliderInput(ns("p1"), label_with_tip("Exposure among Cases (p₁)", "p1"),
                    min = 0.01, max = 0.99, value = 0.50, step = 0.01),
        sliderInput(ns("p2"), label_with_tip("Exposure among Controls (p₂)", "p2"),
                    min = 0.01, max = 0.99, value = 0.30, step = 0.01)
      ),
      column(6,
        numericInput(ns("ratio"), label_with_tip("Control : Case Ratio", "ratio"),
                     value = 1, min = 1, max = 10, step = 1),
        sliderInput(ns("nonresponse"), label_with_tip("Non-Response Rate", "nonresponse"),
                    min = 0, max = 0.50, value = 0, step = 0.01),
        hr(),
        wellPanel(
          style = "background-color: #f8f9fa;",
          h5("Computed Odds Ratio"),
          textOutput(ns("or_display"))
        )
      )
    )
  )
}

mod_case_control_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # Display OR
    output$or_display <- renderText({
      req(input$p1, input$p2)
      or_val <- (input$p1 / (1 - input$p1)) / (input$p2 / (1 - input$p2))
      sprintf("OR = %.3f", or_val)
    })
    
    result <- reactive({
      req(input$confidence, input$power, input$p1, input$p2, input$ratio)
      
      v1 <- validate_proportion(input$p1, "Exposure in cases")
      v2 <- validate_proportion(input$p2, "Exposure in controls")
      if (!isTRUE(v1)) { showNotification(v1, type = "error"); req(FALSE) }
      if (!isTRUE(v2)) { showNotification(v2, type = "error"); req(FALSE) }
      if (input$p1 == input$p2) {
        showNotification("p₁ and p₂ must differ.", type = "error"); req(FALSE)
      }
      
      conf  <- as.numeric(input$confidence)
      power <- as.numeric(input$power)
      res   <- calc_case_control(conf, power, input$p1, input$p2, input$ratio)
      
      n_cases    <- res$n_cases
      n_controls <- res$n_controls
      extra_steps <- c()
      
      if (input$nonresponse > 0) {
        nr_cases    <- calc_nonresponse_adj(n_cases, input$nonresponse)
        nr_controls <- calc_nonresponse_adj(n_controls, input$nonresponse)
        n_cases    <- nr_cases$n_final
        n_controls <- nr_controls$n_final
        extra_steps <- c(extra_steps,
          sprintf("Step A: Non-response adj: cases=%d, controls=%d", n_cases, n_controls))
      }
      
      list(
        base       = res,
        n_adjusted = n_cases,
        n_cases_adj = n_cases,
        n_controls_adj = n_controls,
        extra_steps = extra_steps,
        design     = "Case-Control Study",
        subtitle   = sprintf("Ratio %d:%d (controls:cases)", input$ratio, 1),
        note       = sprintf("Cases = %s, Controls = %s, Total = %s",
                             format_n(n_cases), format_n(n_controls),
                             format_n(n_cases + n_controls))
      )
    })
    
    sensitivity <- reactive({
      req(input$confidence, input$power, input$p1, input$p2, input$ratio)
      conf  <- as.numeric(input$confidence)
      power <- as.numeric(input$power)
      
      # Vary OR (by varying p1)
      p1_range <- seq(0.10, 0.90, by = 0.02)
      sens_p1  <- data.frame(param_value = NA_real_, sample_size = NA_real_,
                             stringsAsFactors = FALSE)
      for (i in seq_along(p1_range)) {
        if (p1_range[i] != input$p2) {
          tryCatch({
            res <- calc_case_control(conf, power, p1_range[i], input$p2, input$ratio)
            or_val <- (p1_range[i] / (1 - p1_range[i])) / (input$p2 / (1 - input$p2))
            sens_p1 <- rbind(sens_p1, data.frame(
              param_value = or_val, sample_size = res$n_total))
          }, error = function(e) {})
        }
      }
      sens_p1 <- sens_p1[complete.cases(sens_p1), ]
      sens_p1$parameter <- "Odds Ratio"
      
      # Vary ratio
      ratio_range <- 1:5
      sens_r <- data.frame(param_value = ratio_range, sample_size = NA_real_)
      for (i in seq_along(ratio_range)) {
        tryCatch({
          res <- calc_case_control(conf, power, input$p1, input$p2, ratio_range[i])
          sens_r$sample_size[i] <- res$n_total
        }, error = function(e) {})
      }
      sens_r$parameter <- "Control:Case Ratio"
      
      list(sens_p = sens_p1, sens_d = sens_r)
    })
    
    list(result = result, sensitivity = sensitivity)
  })
}
