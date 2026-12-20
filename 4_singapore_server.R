
server <- function(input, output, session) {
  
  climate_full <- load_climate_data()
  
  filtered_df <- reactive({
    req(input$date_range, !is.na(input$date_range[1]), !is.na(input$date_range[2]))
    
    df <- climate_full[
      climate_full$time >= input$date_range[1] &
        climate_full$time <= input$date_range[2],
    ]
    
    if (input$month_filter == "NE") {
      df <- df[df$Month %in% c(12, 1, 2, 3), ]
    } else if (input$month_filter == "SW") {
      df <- df[df$Month %in% c(6, 7, 8, 9), ]
    } else if (input$month_filter == "INTER") {
      df <- df[df$Month %in% c(4, 5, 10, 11), ]
    } else if (input$month_filter != "ALL") {
      df <- df[df$Month == as.numeric(input$month_filter), ]
    }
    
    validate(need(nrow(df) >= 10, "Not enough observations for the selected date/season filter."))
    df
  })
  
  target_data <- reactive({
    x <- get_target_series(filtered_df(), input$variable, input$distribution)
    validate(need(length(x) >= 10, "Insufficient positive/valid observations for this variable and distribution."))
    x
  })
  
  mle_result <- reactive({
    run_mle(target_data(), input$distribution)
  })
  
  # 1. Data Explorer
  
  output$eda_summary <- renderPrint({
    df <- filtered_df()
    x <- df[[input$variable]]
    
    cat("Rows:", nrow(df), "| Period:", as.character(min(df$time)), "to", as.character(max(df$time)), "\n")
    cat("Variable:", input$variable, "| Missing (NA):", sum(is.na(x)), "\n")
    
    print(summary(x))
    
    cat("SD:", signif(sd(x, na.rm = TRUE), 6), "| Variance:", signif(var(x, na.rm = TRUE), 6), "\n")
  })
  
  output$eda_ts_plot <- renderPlot({
    df <- filtered_df()
    
    plot(df$time, df[[input$variable]], type = "l", col = "#1f77b4",
         main = paste("Daily", input$variable), xlab = "Date", ylab = input$variable)
  })
  
  output$eda_hist_plot <- renderPlot({
    x <- filtered_df()[[input$variable]]
    x <- x[!is.na(x)]
    
    hist(x, probability = TRUE, breaks = "FD", col = "#a6cee3", border = "white",
         main = paste("Histogram & Density:", input$variable), xlab = input$variable)
    
    if (length(unique(x)) > 5) {
      lines(density(x), col = "#d95f02", lwd = 2)
    }
  })
  
  output$eda_monthly_plot <- renderPlot({
    df <- filtered_df()
    
    agg <- aggregate(df[[input$variable]], by = list(Month = df$Month), FUN = mean, na.rm = TRUE)
    
    plot(agg$Month, agg$x, type = "b", pch = 19, col = "#2b8cbe", xaxt = "n",
         main = paste("Monthly Mean:", input$variable), xlab = "Month", ylab = paste("Mean", input$variable))
    
    axis(1, at = 1:12, labels = month.abb)
  })
  
  output$eda_acf_plot <- renderPlot({
    x <- filtered_df()[[input$variable]]
    x <- x[!is.na(x)]
    
    acf(x, main = paste("Autocorrelation (ACF):", input$variable))
  })
  
  
  # 2. MLE Engine
  
  output$mle_params_table <- renderTable({
    res <- mle_result()
    
    out <- data.frame(
      Parameter = res$param_labels,
      MLE = signif(as.numeric(res$params), 6),
      stringsAsFactors = FALSE
    )
    
    if (!is.null(res$extra)) {
      extra_df <- data.frame(
        Parameter = names(res$extra),
        MLE = signif(as.numeric(res$extra), 6),
        stringsAsFactors = FALSE
      )
      
      out <- rbind(out, extra_df)
    }
    
    out
  }, digits = 6)
  
  output$mle_loglik_box <- renderPrint({
    res <- mle_result()
    
    cat("Distribution:", res$dist, "\n")
    cat("Sample size (n):", length(target_data()), "\n")
    cat("Max Log-Likelihood:", round(res$loglik, 4), "\n")
    cat("Convergence code:", res$convergence, "(0 = converged)\n")
  })
  
  output$mle_scores_table <- renderTable({
    res <- mle_result()
    
    data.frame(
      Score_Component = names(res$scores),
      Value_at_MLE = signif(as.numeric(res$scores), 6),
      stringsAsFactors = FALSE
    )
  }, digits = 6)
  
  output$precip_occurrence_ui <- renderUI({
    if (input$variable == "Precipitation") {
      p_vec <- filtered_df()$Precipitation
      p_vec <- p_vec[!is.na(p_vec)]
      
      p_dry <- mean(p_vec == 0)
      p_wet <- mean(p_vec > 0)
      
      wellPanel(
        h5("Rainfall Occurrence Summary (All Filtered Days)"),
        p(sprintf("Total days: %d | Dry days (== 0): %d (%.2f%%) | Rainy days (> 0): %d (%.2f%%)",
                  length(p_vec), sum(p_vec == 0), p_dry * 100, sum(p_vec > 0), p_wet * 100))
      )
    }
  })
  
  
  # 3. Likelihood Surfaces
  
  surface_grid <- reactive({
    x <- target_data()
    res <- mle_result()
    p1_hat <- res$params[1]
    p2_hat <- res$params[2]
    n_g <- input$grid_res
    
    if (res$dist == "Normal") {
      
      # Narrow grid using 4 standard errors around each MLE
      g1 <- seq(
        p1_hat - 4 * res$se[1],
        p1_hat + 4 * res$se[1],
        length.out = n_g
      )
      
      g2_lower <- max(.Machine$double.eps,
                      p2_hat - 4 * res$se[2])
      g2_upper <- p2_hat + 4 * res$se[2]
      
      g2 <- seq(g2_lower, g2_upper, length.out = n_g)
      
    } else {
      
      # Keep the original grid for Gamma and Weibull
      g1 <- seq(p1_hat * 0.85, p1_hat * 1.15, length.out = n_g)
      g2 <- seq(p2_hat * 0.85, p2_hat * 1.15, length.out = n_g)
    }
    
    z_mat <- matrix(NA_real_, nrow = n_g, ncol = n_g)
    
    for (i in seq_along(g1)) {
      for (j in seq_along(g2)) {
        
        val <- if (res$dist == "Normal") {
          -normal_nll(c(g1[i], log(g2[j])), x)
        } else if (res$dist == "Gamma") {
          -gamma_nll(c(log(g1[i]), log(g2[j])), x)
        } else {
          -weibull_nll(c(log(g1[i]), log(g2[j])), x)
        }
        
        z_mat[i, j] <- if (is.finite(val)) val else NA_real_
      }
    }
    
    list(
      g1 = g1,
      g2 = g2,
      z = z_mat,
      p1_hat = p1_hat,
      p2_hat = p2_hat,
      dist = res$dist
    )
  })
  
  
  output$contour_plot <- renderPlot({
    sg <- surface_grid()
    
    contour(
      sg$g1, sg$g2, sg$z,
      nlevels = 25,
      main = paste(sg$dist, "Log-Likelihood Contour Plot"),
      xlab = names(sg$p1_hat),
      ylab = names(sg$p2_hat)
    )
    
    points(sg$p1_hat, sg$p2_hat, col = "red", pch = 19, cex = 1.5)
  })
  
  output$surface_3d_plot <- renderPlotly({
    sg <- surface_grid()
    
    plot_ly(x = ~sg$g1, y = ~sg$g2, z = ~t(sg$z)) %>%
      add_surface() %>%
      layout(
        title = paste(sg$dist, "3D Log-Likelihood Surface"),
        scene = list(
          xaxis = list(title = names(sg$p1_hat)),
          yaxis = list(title = names(sg$p2_hat)),
          zaxis = list(title = "Log-Likelihood")
        )
      )
  })
  
  
  # 4. Inference & Diagnostics
  
  output$fisher_table <- renderTable({
    res <- mle_result()
    as.data.frame(res$fisher)
  }, rownames = TRUE, digits = 4)
  
  output$ci_comparison_table <- renderTable({
    res <- mle_result()
    
    data.frame(
      Parameter = rownames(res$wald_ci),
      MLE = signif(as.numeric(res$params), 6),
      Std_Error = signif(as.numeric(res$se), 6),
      Wald_Lower = signif(res$wald_ci[, 1], 6),
      Wald_Upper = signif(res$wald_ci[, 2], 6),
      Profile_Lower = signif(res$profile_ci[, 1], 6),
      Profile_Upper = signif(res$profile_ci[, 2], 6),
      stringsAsFactors = FALSE
    )
  }, digits = 6)
  
  output$diag_density_plot <- renderPlot({
    x <- target_data()
    res <- mle_result()
    
    hist(x, probability = TRUE, breaks = 30, col = "#d9f0a3", border = "white",
         main = "Fitted Density vs. Histogram", xlab = input$variable)
    
    if (res$dist == "Normal") {
      curve(dnorm(t, mean = res$params[1], sd = res$params[2]), add = TRUE, col = "red", lwd = 2, xname = "t")
    } else if (res$dist == "Gamma") {
      curve(dgamma(t, shape = res$params[1], rate = res$params[2]), add = TRUE, col = "red", lwd = 2, xname = "t")
    } else {
      curve(dweibull(t, shape = res$params[1], scale = res$params[2]), add = TRUE, col = "red", lwd = 2, xname = "t")
    }
  })
  
  output$diag_qq_plot <- renderPlot({
    x_sorted <- sort(target_data())
    res <- mle_result()
    
    probs <- ppoints(length(x_sorted))
    
    theo_q <- if (res$dist == "Normal") {
      qnorm(probs, mean = res$params[1], sd = res$params[2])
    } else if (res$dist == "Gamma") {
      qgamma(probs, shape = res$params[1], rate = res$params[2])
    } else {
      qweibull(probs, shape = res$params[1], scale = res$params[2])
    }
    
    plot(theo_q, x_sorted, pch = 19, cex = 0.6, col = "#377eb8",
         main = paste(res$dist, "Q-Q Plot"), xlab = "Theoretical Quantiles", ylab = "Observed Quantiles")
    
    abline(0, 1, col = "red", lwd = 2)
  })
  
  output$diag_cdf_plot <- renderPlot({
    x <- target_data()
    res <- mle_result()
    
    plot(ecdf(x), verticals = TRUE, do.points = FALSE,
         main = "Empirical vs. Theoretical CDF", xlab = input$variable, ylab = "Cumulative Probability")
    
    if (res$dist == "Normal") {
      curve(pnorm(t, mean = res$params[1], sd = res$params[2]), add = TRUE, col = "red", lwd = 2, xname = "t")
    } else if (res$dist == "Gamma") {
      curve(pgamma(t, shape = res$params[1], rate = res$params[2]), add = TRUE, col = "red", lwd = 2, xname = "t")
    } else {
      curve(pweibull(t, shape = res$params[1], scale = res$params[2]), add = TRUE, col = "red", lwd = 2, xname = "t")
    }
  })
  
  
  # UPDATED: Ljung-Box Autocorrelation Test
  # Uses the original filtered daily series, including zero-rainfall days.
  
  output$ljung_box_output <- renderPrint({
    
    x <- filtered_df()[[input$variable]]
    x <- x[!is.na(x)]
    
    validate(
      need(length(x) >= 10,
           "Not enough observations for Ljung-Box test.")
    )
    
    lag_used <- min(20, length(x) - 1)
    
    lb <- Box.test(
      x,
      lag = lag_used,
      type = "Ljung-Box"
    )
    
    cat("Ljung-Box Autocorrelation Test (lag =", lag_used, "):\n")
    print(lb)
  })
}
