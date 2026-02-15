# =============================================================================
# SampleSizeR – Server Logic (v2 – Enhanced)
# =============================================================================
# Wires up all study-design modules, renders outputs, handles downloads.
# Uses the design_registry from global.R for a clean, DRY architecture.
#
# Improvements over v1:
#   - Current-value marker on sensitivity plots
#   - Plain-language interpretation panel
#   - Conditional adjustments display (hidden when empty)
#   - Clean structured CSV export
#   - Calculation history log
#   - Comparison data collector
# =============================================================================

server <- function(input, output, session) {
  
  # ---- Initialize all modules ------------------------------------------------
  module_outputs <- list()
  for (id in names(design_registry)) {
    reg <- design_registry[[id]]
    module_outputs[[id]] <- reg$srv_func(id)
  }
  
  # ---- Calculation History ---------------------------------------------------
  calc_history <- reactiveVal(data.frame(
    Time      = character(0),
    Design    = character(0),
    Base_n    = integer(0),
    Adjusted_n = integer(0),
    Note      = character(0),
    stringsAsFactors = FALSE
  ))
  
  # ---- Wire outputs for each design -----------------------------------------
  for (id in names(design_registry)) {
    local({
      local_id <- id
      mod_out  <- module_outputs[[local_id]]
      
      # ---- Value Boxes -------------------------------------------------------
      output[[paste0(local_id, "_vbox_n")]] <- renderValueBox({
        res <- mod_out$result()
        valueBox(
          value    = format_n(res$base$n),
          subtitle = "Base Sample Size",
          icon     = icon("users"),
          color    = "blue"
        )
      })
      
      output[[paste0(local_id, "_vbox_adj")]] <- renderValueBox({
        res <- mod_out$result()
        has_adj <- res$n_adjusted != res$base$n
        valueBox(
          value    = format_n(res$n_adjusted),
          subtitle = if (has_adj) "Adjusted Sample Size" else "Final Sample Size (no adjustments)",
          icon     = icon(if (has_adj) "user-plus" else "user-check"),
          color    = if (has_adj) "orange" else "green"
        )
      })
      
      # ---- Third value box: Design-specific metric ---------------------------
      output[[paste0(local_id, "_vbox_extra")]] <- renderValueBox({
        res <- mod_out$result()
        
        # Pick a useful third metric based on design type
        if (!is.null(res$base$n_total)) {
          # Case-control / cohort: show total
          valueBox(format_n(res$base$n_total), "Total Sample (All Groups)",
                   icon = icon("users"), color = "purple")
        } else if (!is.null(res$base$n_clusters) && !is.na(res$base$n_clusters)) {
          # Cluster / DHS: show number of clusters
          valueBox(format_n(res$base$n_clusters), "Clusters Required",
                   icon = icon("project-diagram"), color = "purple")
        } else if (!is.null(res$base$n_adj)) {
          # Cluster: show DEFF-adjusted
          valueBox(format_n(res$base$n_adj), "Cluster-Adjusted n",
                   icon = icon("layer-group"), color = "purple")
        } else if (!is.null(res$note) && grepl("Total sample", res$note)) {
          # Two-group: extract total from note
          total <- res$n_adjusted * 2
          valueBox(format_n(total), "Total Sample (Both Groups)",
                   icon = icon("users"), color = "purple")
        } else {
          # Fallback: show confidence level info
          conf <- if (!is.null(res$base$params$confidence)) {
            paste0(res$base$params$confidence * 100, "%")
          } else "95%"
          valueBox(conf, "Confidence Level",
                   icon = icon("shield-alt"), color = "purple")
        }
      })
      
      # ---- Formula display ---------------------------------------------------
      output[[paste0(local_id, "_formula")]] <- renderUI({
        res <- mod_out$result()
        withMathJax(HTML(res$base$formula))
      })
      
      # ---- Steps display (conditional adjustments) ---------------------------
      output[[paste0(local_id, "_steps")]] <- renderText({
        res <- mod_out$result()
        all_steps <- res$base$steps
        
        # Only show adjustments section if there are adjustments
        if (length(res$extra_steps) > 0) {
          all_steps <- c(all_steps, "",
                         "--- Adjustments ---",
                         res$extra_steps)
        }
        paste(all_steps, collapse = "\n")
      })
      
      # ---- Interpretation panel ----------------------------------------------
      output[[paste0(local_id, "_interpretation")]] <- renderUI({
        res <- mod_out$result()
        interp <- generate_interpretation(res)
        div(class = "interpretation-box",
          icon("lightbulb", class = "interp-icon"),
          HTML(interp)
        )
      })
      
      # ---- Note display ------------------------------------------------------
      output[[paste0(local_id, "_note")]] <- renderUI({
        res <- mod_out$result()
        if (!is.null(res$note) && nchar(res$note) > 0) {
          div(class = "callout-info",
            icon("info-circle"), " ", strong("Note: "), res$note
          )
        }
      })
      
      # ---- Sensitivity Plot 1 (with current-value marker) --------------------
      output[[paste0(local_id, "_sens_plot1")]] <- renderPlot({
        sens <- mod_out$sensitivity()
        res  <- mod_out$result()
        df   <- sens$sens_p
        req(nrow(df) > 0, any(!is.na(df$sample_size)))
        
        df <- df[!is.na(df$sample_size), ]
        param_label <- unique(df$parameter)[1]
        
        # Determine current value for the marker
        current_val <- NULL
        current_n   <- NULL
        if (grepl("Proportion", param_label, ignore.case = TRUE) ||
            grepl("Incidence", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$p %||% res$base$params$p1
          current_n   <- res$base$n
        } else if (grepl("Margin|Error", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$d
          current_n   <- res$base$n
        } else if (grepl("Std|Deviation|sigma", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$sigma
          current_n   <- res$base$n
        } else if (grepl("Odds", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$OR
          current_n   <- if (!is.null(res$base$n_total)) res$base$n_total else res$base$n
        } else if (grepl("Power", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$power
          current_n   <- res$base$n
        } else if (grepl("Effect", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$effect_size
          current_n   <- res$base$n
        } else if (grepl("Difference|Mean", param_label, ignore.case = TRUE)) {
          current_val <- abs((res$base$params$mu1 %||% 0) - (res$base$params$mu2 %||% 0))
          current_n   <- res$base$n
        } else if (grepl("Population", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$N %||% res$base$N
          current_n   <- if (!is.null(res$base$n_f)) res$base$n_f else res$base$n
        } else if (grepl("Base Sample", param_label, ignore.case = TRUE)) {
          current_val <- res$base$n
          current_n   <- if (!is.null(res$base$n_f)) res$base$n_f else res$base$n
        }
        
        p <- ggplot(df, aes(x = param_value, y = sample_size)) +
          geom_area(alpha = 0.08, fill = "#2196F3") +
          geom_line(color = "#2196F3", linewidth = 1.2) +
          geom_point(color = "#1565C0", size = 1.5, alpha = 0.6) +
          scale_y_continuous(labels = comma) +
          labs(title = paste("Sensitivity:", param_label),
               x = param_label, y = "Sample Size (n)") +
          theme_minimal(base_size = 14) +
          theme(
            plot.title = element_text(face = "bold", size = 13),
            panel.grid.minor = element_blank(),
            plot.background = element_rect(fill = "white", color = NA)
          )
        
        # Add current-value marker
        if (!is.null(current_val) && !is.null(current_n)) {
          p <- p +
            geom_vline(xintercept = current_val, linetype = "dashed",
                       color = "#D32F2F", linewidth = 0.8, alpha = 0.7) +
            geom_point(data = data.frame(x = current_val, y = current_n),
                       aes(x = x, y = y), color = "#D32F2F", size = 4, shape = 18) +
            annotate("label", x = current_val, y = current_n,
                     label = paste0("Current\nn=", format_n(current_n)),
                     fill = "#FFEBEE", color = "#D32F2F", size = 3,
                     fontface = "bold", vjust = -0.5)
        }
        p
      })
      
      # ---- Sensitivity Plot 2 (with current-value marker) --------------------
      output[[paste0(local_id, "_sens_plot2")]] <- renderPlot({
        sens <- mod_out$sensitivity()
        res  <- mod_out$result()
        df   <- sens$sens_d
        req(nrow(df) > 0, any(!is.na(df$sample_size)))
        
        df <- df[!is.na(df$sample_size), ]
        param_label <- unique(df$parameter)[1]
        
        # Determine current value for the marker
        current_val <- NULL
        current_n   <- NULL
        if (grepl("DEFF|Design Effect", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$deff %||% res$base$deff
          current_n   <- if (!is.null(res$base$n_adj)) res$base$n_adj
                         else if (!is.null(res$base$n_final)) res$base$n_final
                         else res$base$n
        } else if (grepl("Margin|Error", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$d
          current_n   <- res$base$n
        } else if (grepl("Power", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$power
          current_n   <- res$base$n
        } else if (grepl("Ratio", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$ratio
          current_n   <- if (!is.null(res$base$n_total)) res$base$n_total else res$base$n
        } else if (grepl("Std|Deviation|sigma", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$sigma
          current_n   <- res$base$n
        } else if (grepl("Proportion", param_label, ignore.case = TRUE)) {
          current_val <- res$base$params$p
          current_n   <- if (!is.null(res$base$n_adj)) res$base$n_adj
                         else if (!is.null(res$base$n_final)) res$base$n_final
                         else res$base$n
        } else if (grepl("Base Sample", param_label, ignore.case = TRUE)) {
          current_val <- res$base$n
          current_n   <- if (!is.null(res$base$n_f)) res$base$n_f else res$base$n
        }
        
        p <- ggplot(df, aes(x = param_value, y = sample_size)) +
          geom_area(alpha = 0.08, fill = "#FF9800") +
          geom_line(color = "#FF9800", linewidth = 1.2) +
          geom_point(color = "#E65100", size = 1.5, alpha = 0.6) +
          scale_y_continuous(labels = comma) +
          labs(title = paste("Sensitivity:", param_label),
               x = param_label, y = "Sample Size (n)") +
          theme_minimal(base_size = 14) +
          theme(
            plot.title = element_text(face = "bold", size = 13),
            panel.grid.minor = element_blank(),
            plot.background = element_rect(fill = "white", color = NA)
          )
        
        # Add current-value marker
        if (!is.null(current_val) && !is.null(current_n)) {
          p <- p +
            geom_vline(xintercept = current_val, linetype = "dashed",
                       color = "#D32F2F", linewidth = 0.8, alpha = 0.7) +
            geom_point(data = data.frame(x = current_val, y = current_n),
                       aes(x = x, y = y), color = "#D32F2F", size = 4, shape = 18) +
            annotate("label", x = current_val, y = current_n,
                     label = paste0("Current\nn=", format_n(current_n)),
                     fill = "#FFF3E0", color = "#E65100", size = 3,
                     fontface = "bold", vjust = -0.5)
        }
        p
      })
      
      # ---- Parameters Table --------------------------------------------------
      output[[paste0(local_id, "_params_table")]] <- DT::renderDataTable({
        res <- mod_out$result()
        df  <- make_summary_df(res$base, res$design)
        DT::datatable(df, options = list(dom = "t", pageLength = 20),
                      rownames = FALSE, class = "compact stripe")
      })
      
      # ---- Summary Text ------------------------------------------------------
      output[[paste0(local_id, "_summary_text")]] <- renderText({
        res <- mod_out$result()
        lines <- c(
          paste("Design:", res$design),
          paste("Date:", Sys.Date()),
          paste("Base n:", format_n(res$base$n)),
          paste("Adjusted n:", format_n(res$n_adjusted))
        )
        if (!is.null(res$note) && nchar(res$note) > 0) {
          lines <- c(lines, paste("Note:", res$note))
        }
        paste(lines, collapse = "\n")
      })
      
      # ---- Log to History (on result change) ---------------------------------
      observeEvent(mod_out$result(), {
        res <- mod_out$result()
        new_row <- data.frame(
          Time       = format(Sys.time(), "%H:%M:%S"),
          Design     = res$design,
          Base_n     = res$base$n,
          Adjusted_n = res$n_adjusted,
          Note       = if (!is.null(res$note)) substr(res$note, 1, 80) else "",
          stringsAsFactors = FALSE
        )
        current <- calc_history()
        # Keep last 50 entries and avoid duplicate consecutive entries
        if (nrow(current) == 0 ||
            current$Design[nrow(current)] != new_row$Design ||
            current$Base_n[nrow(current)] != new_row$Base_n) {
          updated <- rbind(current, new_row)
          if (nrow(updated) > 50) updated <- tail(updated, 50)
          calc_history(updated)
        }
      }, ignoreInit = TRUE)
      
      # ---- CSV Download (Clean Structured) -----------------------------------
      output[[paste0(local_id, "_dl_csv")]] <- downloadHandler(
        filename = function() {
          paste0("SampleSizeR_", local_id, "_", Sys.Date(), ".csv")
        },
        content = function(file) {
          res <- mod_out$result()
          export_df <- build_export_df(res)
          write.csv(export_df, file, row.names = FALSE)
        }
      )
      
      # ---- HTML Report Download ----------------------------------------------
      output[[paste0(local_id, "_dl_report")]] <- downloadHandler(
        filename = function() {
          paste0("SampleSizeR_Report_", local_id, "_", Sys.Date(), ".html")
        },
        content = function(file) {
          res  <- mod_out$result()
          
          params_list <- list(
            design        = res$design,
            subtitle      = if (!is.null(res$subtitle)) res$subtitle else "",
            base_n        = res$base$n,
            adjusted_n    = res$n_adjusted,
            formula_tex   = res$base$formula,
            steps         = paste(c(res$base$steps,
                                    if (length(res$extra_steps) > 0)
                                      c("", "--- Adjustments ---", res$extra_steps)
                                    else character(0)),
                                  collapse = "\n"),
            note          = if (!is.null(res$note)) res$note else "",
            interpretation = generate_interpretation(res),
            params_df     = make_summary_df(res$base, res$design),
            calc_date     = as.character(Sys.Date())
          )
          
          temp_rmd <- file.path(tempdir(), "report_template.Rmd")
          file.copy("report_template.Rmd", temp_rmd, overwrite = TRUE)
          
          rmarkdown::render(
            input       = temp_rmd,
            output_file = file,
            params      = params_list,
            envir       = new.env(parent = globalenv()),
            quiet       = TRUE
          )
        }
      )
    })  # end local()
  }  # end for loop
  
  # ---- History table output --------------------------------------------------
  output$history_table <- DT::renderDataTable({
    df <- calc_history()
    DT::datatable(df,
      options = list(dom = "tp", pageLength = 15, order = list(list(0, "desc"))),
      rownames = FALSE, class = "compact stripe hover",
      colnames = c("Time", "Study Design", "Base n", "Adjusted n", "Note")
    )
  })
  
  # ---- Comparison logic ------------------------------------------------------
  # Collect latest results from all modules for the comparison tab
  comparison_data <- reactive({
    results <- list()
    for (id in names(design_registry)) {
      tryCatch({
        res <- module_outputs[[id]]$result()
        results[[id]] <- data.frame(
          Design     = res$design,
          Base_n     = res$base$n,
          Adjusted_n = res$n_adjusted,
          stringsAsFactors = FALSE
        )
      }, error = function(e) {})
    }
    if (length(results) > 0) {
      do.call(rbind, results)
    } else {
      data.frame(Design = character(0), Base_n = integer(0),
                 Adjusted_n = integer(0))
    }
  })
  
  output$comparison_chart <- renderPlot({
    df <- comparison_data()
    req(nrow(df) > 0)
    
    # Reshape for plotting
    df$Design <- factor(df$Design, levels = df$Design)
    
    # Use long format
    df_long <- rbind(
      data.frame(Design = df$Design, Type = "Base", n = df$Base_n),
      data.frame(Design = df$Design, Type = "Adjusted", n = df$Adjusted_n)
    )
    df_long$Type <- factor(df_long$Type, levels = c("Base", "Adjusted"))
    
    ggplot(df_long, aes(x = Design, y = n, fill = Type)) +
      geom_col(position = "dodge", width = 0.7) +
      geom_text(aes(label = format_n(n)), position = position_dodge(width = 0.7),
                vjust = -0.5, size = 3.5, fontface = "bold") +
      scale_fill_manual(values = c("Base" = "#1565C0", "Adjusted" = "#FF9800")) +
      scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
      labs(title = "Sample Size Comparison Across Active Designs",
           x = NULL, y = "Sample Size", fill = NULL) +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(angle = 30, hjust = 1, size = 10),
        plot.title = element_text(face = "bold"),
        legend.position = "top",
        plot.background = element_rect(fill = "white", color = NA)
      )
  })
  
  output$comparison_table <- DT::renderDataTable({
    df <- comparison_data()
    req(nrow(df) > 0)
    df$Multiplier <- round(df$Adjusted_n / df$Base_n, 2)
    DT::datatable(df,
      options = list(dom = "t", pageLength = 15),
      rownames = FALSE, class = "compact stripe hover",
      colnames = c("Study Design", "Base n", "Adjusted n", "Adjustment Factor")
    )
  })
}
