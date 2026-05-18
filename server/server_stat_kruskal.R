#__________________________________________________________________________________________________________
# KRUSKAL-WALLIS SERVER
#__________________________________________________________________________________________________________

observeEvent(input$main_column_select, {
  df  <- isolate(df_to_use())
  num <- if (!is.null(df)) names(df)[sapply(df, is.numeric)]  else character(0)
  fac <- if (!is.null(df)) names(df)[!sapply(df, is.numeric)] else character(0)
  updateSelectInput(session, "kruskal_outcome",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "kruskal_group",
                    choices  = c("", input$main_column_select),
                    selected = if (length(fac) >= 1) fac[1] else "")
})

kruskal_inputs <- reactive({
  df <- df_to_use()
  req(df,
      nchar(input$kruskal_outcome %||% "") > 0,
      nchar(input$kruskal_group   %||% "") > 0)
  yv <- input$kruskal_outcome
  gv <- input$kruskal_group
  if (!all(c(yv, gv) %in% names(df))) return(NULL)
  list(
    df = data.frame(y = df[[yv]], g = factor(df[[gv]])),
    y  = yv, g = gv
  )
})

output$kruskal_results <- renderPrint({
  s <- kruskal_inputs()
  if (is.null(s)) { cat("Select an outcome and group variable.\n"); return() }
  tryCatch(print(kruskal.test(y ~ g, data = s$df)),
           error = function(e) cat("Kruskal-Wallis failed:", conditionMessage(e), "\n"))
})

output$kruskal_effect_size <- renderPrint({
  s <- kruskal_inputs()
  if (is.null(s)) { cat("Select an outcome and group variable.\n"); return() }
  tryCatch({
    eff <- rstatix::kruskal_effsize(s$df, y ~ g)
    print(eff)
  }, error = function(e) cat("Could not compute ε²:", conditionMessage(e), "\n"))
})

output$kruskal_posthoc_out <- renderPrint({
  s <- kruskal_inputs()
  if (is.null(s)) { cat("Select an outcome and group variable.\n"); return() }
  if (identical(input$kruskal_posthoc, "none")) {
    cat("Post-hoc test: None selected.\n")
    return()
  }
  adjust <- input$kruskal_adjust %||% "bonferroni"
  tryCatch({
    res <- rstatix::dunn_test(s$df, y ~ g, p.adjust.method = adjust)
    print(as.data.frame(res), row.names = FALSE)
  }, error = function(e) cat("Dunn's test failed:", conditionMessage(e), "\n"))
})

output$kruskal_boxplot <- renderPlot({
  s <- kruskal_inputs(); req(s)
  p <- ggplot(s$df, aes(x = g, y = y, fill = g)) +
    geom_boxplot(alpha = 0.7, outlier.alpha = 0.6) +
    geom_jitter(width = 0.15, alpha = 0.4, size = 1.4) +
    labs(x = s$g, y = s$y) +
    theme_minimal() +
    theme(legend.position = "none")
  tryCatch({
    p + stat_compare_means(method = "kruskal.test", label.y.npc = 0.95)
  }, error = function(e) p)
})
