#__________________________________________________________________________________________________________
# CHI-SQUARED SERVER
# CHISQ000
#__________________________________________________________________________________________________________

# Update variable picker choices from the column select
observeEvent(input$main_column_select, {
  updateSelectInput(session, "chisquared_input1", choices = input$main_column_select)
  updateSelectInput(session, "chisquared_input2", choices = input$main_column_select)
})

# Build a 2-D contingency table from the two selected columns
cs_data <- reactive({
  df <- df_to_use()
  v1 <- input$chisquared_input1
  v2 <- input$chisquared_input2
  req(df, v1, v2)
  if (!all(c(v1, v2) %in% names(df))) return(NULL)
  dat <- data.frame(df[[v1]], df[[v2]])
  colnames(dat) <- c(v1, v2)
  table(dat)
})

# Contingency table with margin sums
output$cs_contingency_table <- renderPrint({
  tab <- cs_data()
  if (is.null(tab)) { cat("Select two categorical variables.\n"); return() }
  print(addmargins(tab))
})

# Row proportions
output$cs_prop_table <- renderPrint({
  tab <- cs_data()
  if (is.null(tab)) { cat("Select two categorical variables.\n"); return() }
  print(round(prop.table(tab, 1), 3))
})

# Test results (chisq.test or fisher.test)
output$cs_results <- renderPrint({
  tab <- cs_data()
  if (is.null(tab)) { cat("Select two categorical variables.\n"); return() }
  if (isTRUE(input$cs_use_fisher)) {
    print(tryCatch(fisher.test(tab),
                   error = function(e) {
                     cat("Fisher's exact test failed:", conditionMessage(e), "\n")
                     cat("Falling back to chi-squared test.\n")
                     chisq.test(tab, correct = isTRUE(input$cs_yates_correction_box))
                   }))
  } else {
    print(chisq.test(tab, correct = isTRUE(input$cs_yates_correction_box)))
  }
})

# Mosaic plot
output$cs_mosiac_plot <- renderPlot({
  tab <- cs_data(); req(tab)
  mosaic(tab, gp = shading_max, main = "Mosaic Plot")
})

# Stacked bar plot (horizontal proportions)
output$cs_barplot <- renderPlot({
  x <- cs_data(); req(x)

  levI <- nrow(x); levJ <- ncol(x)
  dosu <- as.vector(t(x))

  bunbo <- c()
  for (i in 1:levI) {
    ds <- c()
    for (j in 1:levJ) ds <- c(ds, dosu[(i - 1) * levJ + j])
    bunbo <- c(bunbo, rep(sum(ds), levJ))
  }
  hyohir <- dosu / bunbo

  zuhir <- c()
  for (i in levI:1) {
    for (j in 1:levJ) {
      zuhir <- c(zuhir, hyohir[(i - 1) * levJ + j])
    }
  }

  zubar <- matrix(c(zuhir), nc = levJ, byrow = TRUE)
  rownames(zubar) <- rev(rownames(x))
  colnames(zubar) <- colnames(x)

  par(mar = c(5, 6, 2, 4))
  barplot(t(zubar), horiz = TRUE, las = 1, xlab = "Proportion",
          col = gray.colors(ncol(x)))
  legend("bottomright", legend = colnames(zubar), fill = gray.colors(ncol(x)))
})

# χ² distribution plot with rejection region and test statistic
output$cs_chi_stat <- renderPlot({
  tab <- cs_data(); req(tab)
  cs  <- chisq.test(tab, correct = isTRUE(input$cs_yates_correction_box))

  alpha <- 0.05
  dof   <- as.numeric(cs$parameter)

  funcShaded <- function(x) {
    y <- dchisq(x, df = dof)
    y[x < qchisq(alpha, df = dof, lower.tail = FALSE)] <- NA
    y
  }

  ggplot(data.frame(x = c(0, qchisq(0.999, df = dof, lower.tail = TRUE))), aes(x = x)) +
    stat_function(fun = dchisq, args = list(df = dof)) +
    stat_function(fun = funcShaded, geom = "area", alpha = 0.8, fill = "tomato") +
    theme_minimal() +
    geom_vline(xintercept = cs$statistic, color = "steelblue") +
    geom_text(aes(x = cs$statistic, y = 0.025,
                  label = paste0("Test statistic = ", round(cs$statistic, 3))),
              colour = "steelblue", angle = 90, vjust = 1.3) +
    ggtitle(paste0("Chi-square distribution (df = ", dof, ")")) +
    theme(plot.title = element_text(face = "bold", hjust = 0.5)) +
    labs(x = "x", y = "Density")
})

# Effect size — Cramér's V
output$cs_effect_size <- renderPrint({
  tab <- cs_data()
  if (is.null(tab)) { cat("Select two categorical variables.\n"); return() }
  tryCatch(print(cramers_v(tab)),
           error = function(e) cat("Could not compute Cramér's V:", conditionMessage(e), "\n"))
})

# Expected cell frequencies (assumption check)
output$cs_expected_cells <- renderPrint({
  tab <- cs_data()
  if (is.null(tab)) { cat("Select two categorical variables.\n"); return() }
  cs  <- chisq.test(tab, correct = FALSE)
  expected <- cs$expected
  cat("Expected cell frequencies:\n")
  print(round(expected, 2))
  n_low <- sum(expected < 5)
  if (n_low > 0) {
    cat(sprintf("\nWarning: %d cell(s) have expected frequency < 5. Consider Fisher's exact test.\n", n_low))
  } else {
    cat("\nAll expected frequencies >= 5. Chi-squared assumption met.\n")
  }
})
