#__________________________________________________________________________________________________________
# VARIANCE TESTS SERVER (F-test / Levene / Bartlett)
#__________________________________________________________________________________________________________

observeEvent(input$main_column_select, {
  df  <- isolate(df_to_use())
  num <- if (!is.null(df)) names(df)[sapply(df, is.numeric)]  else character(0)
  fac <- if (!is.null(df)) names(df)[!sapply(df, is.numeric)] else character(0)
  updateSelectInput(session, "variance_outcome",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "variance_group",
                    choices  = c("", input$main_column_select),
                    selected = if (length(fac) >= 1) fac[1] else "")
})

variance_inputs <- reactive({
  df <- df_to_use()
  req(df,
      nchar(input$variance_outcome %||% "") > 0,
      nchar(input$variance_group   %||% "") > 0)
  yv <- input$variance_outcome
  gv <- input$variance_group
  if (!all(c(yv, gv) %in% names(df))) return(NULL)
  list(
    df = data.frame(y = df[[yv]], g = factor(df[[gv]])),
    y  = yv, g = gv
  )
})

output$variance_results <- renderPrint({
  s <- variance_inputs()
  if (is.null(s)) { cat("Select an outcome and group variable.\n"); return() }
  test <- input$variance_test %||% "ftest"
  tryCatch({
    if (test == "ftest") {
      lvl <- levels(s$df$g)
      if (length(lvl) != 2) {
        cat("F-test requires exactly 2 groups; found", length(lvl), ".\n")
        cat("Switch to Levene's or Bartlett's for >2 groups.\n")
        return()
      }
      x <- s$df$y[s$df$g == lvl[1]]
      y <- s$df$y[s$df$g == lvl[2]]
      print(var.test(x, y))
    } else if (test == "levene") {
      center <- if (identical(input$variance_center, "mean")) mean else median
      print(car::leveneTest(y ~ g, data = s$df, center = center))
    } else if (test == "bartlett") {
      print(bartlett.test(y ~ g, data = s$df))
    }
  }, error = function(e) cat("Test failed:", conditionMessage(e), "\n"))
})

output$variance_summary <- renderPrint({
  s <- variance_inputs()
  if (is.null(s)) { cat("Select an outcome and group variable.\n"); return() }
  out <- aggregate(y ~ g, data = s$df,
                   FUN = function(z) c(n = length(z), var = var(z), sd = sd(z)))
  out <- do.call(data.frame, out)
  colnames(out) <- c(s$g, "n", "var", "sd")
  print(out, row.names = FALSE)
})

output$variance_boxplot <- renderPlot({
  s <- variance_inputs(); req(s)
  ggplot(s$df, aes(x = g, y = y, fill = g)) +
    geom_boxplot(alpha = 0.7, outlier.alpha = 0.6) +
    geom_jitter(width = 0.15, alpha = 0.4, size = 1.4) +
    labs(x = s$g, y = s$y) +
    theme_minimal() +
    theme(legend.position = "none")
})
