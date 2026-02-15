# =============================================================================
# Module: Cohort Study
# =============================================================================

mod_cohort_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(6,
        selectInput(ns("confidence"), label_with_tip("Confidence Level", "confidence"),
                    choices = confidence_choices, selected = 0.95),
        selectInput(ns("power"), label_with_tip("Power (1 − β)", "power"),
                    choices = power_choices, selected = 0.80),
        sliderInput(ns("p1"), label_with_tip("Incidence in Exposed (p₁)", "p1"),
                    min = 0.01, max = 0.99, value = 0.30, step = 0.01),
        sliderInput(ns("p2"), label_with_tip("Incidence in Unexposed (p₂)", "p2"),
                    min = 0.01, max = 0.99, value = 0.15, step = 0.01)
      ),
      column(6,
        numericInput(ns("ratio"), label_with_tip("Unexposed : Exposed Ratio", "ratio"),
                     value = 1, min = 1, max = 10, step = 1),
        sliderInput(ns("nonresponse"), label_with_tip("Non-Response Rate", "nonresponse"),
                    min = 0, max = 0.50, value = 0, step = 0.01),
        hr(),
        wellPanel(
          style = "background-color: #f8f9fa;",
          h5("Computed Risk Ratio"),
          textOutput(ns("rr_display"))
        )
      )
    )
  )
}

mod_cohort_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    output$rr_display <- renderText({
      req(input$p1, input$p2)
      sprintf("RR = %.3f", input$p1 / input$p2)
    })
    
    result <- reactive({
      req(input$confidence, input$power, input$p1, input$p2, input$ratio)
      
      v1 <- validate_proportion(input$p1, "Incidence in exposed")
      v2 <- validate_proportion(input$p2, "Incidence in unexposed")
      if (!isTRUE(v1)) { showNotification(v1, type = "error"); req(FALSE) }
      if (!isTRUE(v2)) { showNotification(v2, type = "error"); req(FALSE) }
      if (input$p1 == input$p2) {
        showNotification("p₁ and p₂ must differ.", type = "error"); req(FALSE)
      }
      
      conf  <- as.numeric(input$confidence)
      power <- as.numeric(input$power)
      res   <- calc_cohort(conf, power, input$p1, input$p2, input$ratio)
      
      n_exposed   <- res$n_exposed
      n_unexposed <- res$n_unexposed
      extra_steps <- c()
      
      if (input$nonresponse > 0) {
        nr_e <- calc_nonresponse_adj(n_exposed, input$nonresponse)
        nr_u <- calc_nonresponse_adj(n_unexposed, input$nonresponse)
        n_exposed   <- nr_e$n_final
        n_unexposed <- nr_u$n_final
        extra_steps <- c(extra_steps,
          sprintf("Step A: Non-response adj: exposed=%d, unexposed=%d",
                  n_exposed, n_unexposed))
      }
      
      list(
        base       = res,
        n_adjusted = n_exposed,
        n_exposed_adj  = n_exposed,
        n_unexposed_adj = n_unexposed,
        extra_steps = extra_steps,
        design     = "Cohort Study",
        subtitle   = sprintf("Ratio %d:%d (unexposed:exposed)", input$ratio, 1),
        note       = sprintf("Exposed = %s, Unexposed = %s, Total = %s",
                             format_n(n_exposed), format_n(n_unexposed),
                             format_n(n_exposed + n_unexposed))
      )
    })
    
    sensitivity <- reactive({
      req(input$confidence, input$power, input$p1, input$p2, input$ratio)
      conf  <- as.numeric(input$confidence)
      power <- as.numeric(input$power)
      
      # Vary p1 (exposed incidence)
      p1_range <- seq(0.05, 0.80, by = 0.02)
      sens_p1  <- data.frame(param_value = p1_range, sample_size = NA_real_)
      for (i in seq_along(p1_range)) {
        if (p1_range[i] != input$p2) {
          tryCatch({
            res <- calc_cohort(conf, power, p1_range[i], input$p2, input$ratio)
            sens_p1$sample_size[i] <- res$n_total
          }, error = function(e) {})
        }
      }
      sens_p1$parameter <- "Incidence in Exposed (p₁)"
      
      # Vary power
      pwr_range <- seq(0.50, 0.99, by = 0.01)
      sens_pwr  <- data.frame(param_value = pwr_range, sample_size = NA_real_)
      for (i in seq_along(pwr_range)) {
        tryCatch({
          res <- calc_cohort(conf, pwr_range[i], input$p1, input$p2, input$ratio)
          sens_pwr$sample_size[i] <- res$n_total
        }, error = function(e) {})
      }
      sens_pwr$parameter <- "Power"
      
      list(sens_p = sens_p1, sens_d = sens_pwr)
    })
    
    list(result = result, sensitivity = sensitivity)
  })
}
