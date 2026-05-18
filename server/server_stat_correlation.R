#__________________________________________________________________________________________________________
# CORRELATION SERVER (Pearson / Spearman / Kendall — pairwise + matrix)
#__________________________________________________________________________________________________________

observeEvent(input$main_column_select, {
  df  <- isolate(df_to_use())
  num <- if (!is.null(df)) names(df)[sapply(df, is.numeric)] else character(0)
  updateSelectInput(session, "corr_var1",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "corr_var2",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 2) num[2] else "")
  updatePickerInput(session, "corr_vars",
                    choices  = input$main_column_select,
                    selected = if (length(num) >= 2) num else NULL)
})

# ── Pairwise mode ────────────────────────────────────────────────────────────
corr_pair_inputs <- reactive({
  df <- df_to_use()
  req(df,
      nchar(input$corr_var1 %||% "") > 0,
      nchar(input$corr_var2 %||% "") > 0)
  v1 <- input$corr_var1; v2 <- input$corr_var2
  if (!all(c(v1, v2) %in% names(df))) return(NULL)
  list(df = df, v1 = v1, v2 = v2)
})

corr_pair_test <- reactive({
  s <- corr_pair_inputs(); req(s)
  tryCatch(
    cor.test(s$df[[s$v1]], s$df[[s$v2]],
             method = input$corr_method %||% "pearson",
             alternative = input$corr_alt %||% "two.sided",
             conf.level = 1 - (input$corr_alpha %||% 0.05)),
    error = function(e) NULL
  )
})

output$corr_results <- renderPrint({
  s <- corr_pair_inputs()
  if (is.null(s)) { cat("Select two numeric variables.\n"); return() }
  res <- corr_pair_test()
  if (is.null(res)) { cat("Test failed (check that both variables are numeric).\n"); return() }
  print(res)
  alpha <- input$corr_alpha %||% 0.05
  cat("\nDecision at α =", alpha, ": ",
      if (res$p.value < alpha) "REJECT H0 (correlation differs from 0)"
      else                      "FAIL TO REJECT H0", "\n")
})

output$corr_scatter <- renderPlot({
  s   <- corr_pair_inputs(); req(s)
  res <- corr_pair_test();   req(res)
  label <- sprintf("%s = %.3f, p = %.4g",
                   if (identical(input$corr_method, "spearman")) "ρ"
                   else if (identical(input$corr_method, "kendall")) "τ"
                   else "r",
                   as.numeric(res$estimate), res$p.value)
  ggplot(s$df, aes(x = .data[[s$v1]], y = .data[[s$v2]])) +
    geom_point(alpha = 0.6, size = 2) +
    geom_smooth(method = "lm", se = TRUE, color = "steelblue") +
    annotate("label", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.4,
             label = label, fill = "white", label.size = 0.3) +
    labs(x = s$v1, y = s$v2) +
    theme_minimal()
})

# ── Matrix mode ──────────────────────────────────────────────────────────────
corr_matrix_data <- reactive({
  df <- df_to_use()
  vars <- input$corr_vars
  req(df, length(vars) >= 2)
  num_vars <- vars[sapply(df[vars], is.numeric)]
  if (length(num_vars) < 2) return(NULL)
  df[, num_vars, drop = FALSE]
})

corr_matrix_compute <- reactive({
  d <- corr_matrix_data(); req(d)
  method <- input$corr_method %||% "pearson"
  rmat <- cor(d, use = "pairwise.complete.obs", method = method)
  n    <- ncol(d)
  pmat <- matrix(NA_real_, n, n, dimnames = list(colnames(d), colnames(d)))
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (i == j) { pmat[i, j] <- NA; next }
      tst <- tryCatch(cor.test(d[[i]], d[[j]], method = method), error = function(e) NULL)
      pmat[i, j] <- if (!is.null(tst)) tst$p.value else NA
    }
  }
  list(r = rmat, p = pmat)
})

output$corr_matrix_r <- renderPrint({
  m <- corr_matrix_compute()
  if (is.null(m)) { cat("Select ≥2 numeric variables.\n"); return() }
  print(round(m$r, 3))
})

output$corr_matrix_p <- renderPrint({
  m <- corr_matrix_compute()
  if (is.null(m)) { cat("Select ≥2 numeric variables.\n"); return() }
  print(round(m$p, 4))
})

output$corr_heatmap <- renderPlot({
  m <- corr_matrix_compute(); req(m)
  rmat <- m$r
  long <- as.data.frame(as.table(rmat))
  colnames(long) <- c("Var1", "Var2", "r")
  ggplot(long, aes(x = Var1, y = Var2, fill = r)) +
    geom_tile(color = "white") +
    geom_text(aes(label = sprintf("%.2f", r)), size = 3.5) +
    scale_fill_gradient2(low = "#3498db", mid = "white", high = "#e74c3c",
                         midpoint = 0, limits = c(-1, 1)) +
    labs(x = NULL, y = NULL, fill = "r") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
})
