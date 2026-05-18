#__________________________________________________________________________________________________________
# WILCOXON / MANN-WHITNEY SERVER
# WILCOX000
#__________________________________________________________________________________________________________

# Update variable picker choices from the column select
observeEvent(input$main_column_select, {
  updateSelectInput(session, "wilcox_input1",            choices = input$main_column_select)
  updateSelectInput(session, "wilcox_input2",            choices = input$main_column_select)
  updateSelectInput(session, "wilcox_group_numerical",   choices = input$main_column_select)
  updateSelectInput(session, "wilcox_group_categorical", choices = input$main_column_select)
})

# ── Extract the two samples based on input mode ──────────────────────────────
wilcox_samples <- reactive({
  df <- df_to_use()
  if (is.null(df)) return(NULL)
  if (input$wilcox_data_import_options == "num_col") {
    v1 <- input$wilcox_input1; v2 <- input$wilcox_input2
    if (!all(c(v1, v2) %in% names(df))) return(NULL)
    list(x = df[[v1]], y = df[[v2]],
         x_name = v1,  y_name = v2)
  } else {
    nv <- input$wilcox_group_numerical
    cv <- input$wilcox_group_categorical
    if (!all(c(nv, cv) %in% names(df))) return(NULL)
    groups <- sort(unique(as.character(df[[cv]])))
    if (length(groups) < 2) return(NULL)
    list(x      = df[[nv]][df[[cv]] == groups[1]],
         y      = df[[nv]][df[[cv]] == groups[2]],
         x_name = paste0(nv, " | ", cv, "=", groups[1]),
         y_name = paste0(nv, " | ", cv, "=", groups[2]))
  }
})

# ── Run the actual wilcox.test ───────────────────────────────────────────────
wilcox_run <- reactive({
  s <- wilcox_samples()
  req(s)
  paired <- input$wilcox_test_options == "paired"
  alt    <- input$wilcox_alternative %||% "two.sided"
  tryCatch(
    wilcox.test(s$x, s$y, paired = paired, alternative = alt, conf.int = TRUE),
    error = function(e) NULL
  )
})

# ── Results print ────────────────────────────────────────────────────────────
output$wilcox_results <- renderPrint({
  res <- wilcox_run()
  if (is.null(res)) { cat("Select valid variables to run the test.\n"); return() }
  print(res)
  alpha <- input$wilcox_alpha %||% 0.05
  cat("\nDecision at α =", alpha, ": ",
      if (res$p.value < alpha) "REJECT H0" else "FAIL TO REJECT H0", "\n")
})

# ── Boxplot ──────────────────────────────────────────────────────────────────
output$wilcox_boxplot <- renderPlot({
  s <- wilcox_samples(); req(s)
  df_plot <- data.frame(
    value = c(s$x, s$y),
    group = factor(c(rep(s$x_name, length(s$x)),
                     rep(s$y_name, length(s$y))),
                   levels = c(s$x_name, s$y_name))
  )
  ggplot(df_plot, aes(x = group, y = value, fill = group)) +
    geom_boxplot(alpha = 0.7, outlier.alpha = 0.6) +
    geom_jitter(width = 0.15, alpha = 0.4, size = 1.4) +
    theme_minimal() +
    theme(legend.position = "none",
          axis.text.x = element_text(size = 11)) +
    labs(x = NULL, y = "Value")
})

# ── Null distribution plot (normal approximation of W) ───────────────────────
output$wilcox_distribution_plot <- renderPlot({
  s   <- wilcox_samples(); req(s)
  res <- wilcox_run();     req(res)

  alpha <- input$wilcox_alpha %||% 0.05
  alt   <- input$wilcox_alternative %||% "two.sided"
  paired <- input$wilcox_test_options == "paired"

  n1 <- length(s$x); n2 <- length(s$y)
  W  <- as.numeric(res$statistic)

  # Normal approximation: mean and SD of W under H0
  if (paired) {
    n  <- n1
    mu <- n * (n + 1) / 4
    sg <- sqrt(n * (n + 1) * (2 * n + 1) / 24)
  } else {
    mu <- n1 * n2 / 2
    sg <- sqrt(n1 * n2 * (n1 + n2 + 1) / 12)
  }
  z_obs <- (W - mu) / sg

  z_grid <- seq(-4, 4, length.out = 400)
  d_grid <- dnorm(z_grid)
  df_curve <- data.frame(z = z_grid, d = d_grid)

  crit <- switch(alt,
    "two.sided" = qnorm(1 - alpha / 2),
    "greater"   = qnorm(1 - alpha),
    "less"      = qnorm(alpha))

  shade <- switch(alt,
    "two.sided" = data.frame(z = c(z_grid[z_grid >=  crit], z_grid[z_grid <= -crit]),
                              d = c(d_grid[z_grid >=  crit], d_grid[z_grid <= -crit])),
    "greater"   = data.frame(z = z_grid[z_grid >=  crit], d = d_grid[z_grid >=  crit]),
    "less"      = data.frame(z = z_grid[z_grid <=  crit], d = d_grid[z_grid <=  crit]))

  ggplot(df_curve, aes(x = z, y = d)) +
    geom_area(data = shade, aes(x = z, y = d), fill = "tomato", alpha = 0.35) +
    geom_line(linewidth = 0.7) +
    geom_vline(xintercept = z_obs, color = "steelblue", linetype = "dashed", linewidth = 0.7) +
    annotate("text", x = z_obs, y = max(d_grid) * 0.9,
             label = sprintf("z = %.2f", z_obs),
             color = "steelblue", angle = 90, vjust = -0.3) +
    labs(title = sprintf("Null distribution of W (normal approx., n1=%d, n2=%d)", n1, n2),
         x = "Standardised W", y = "Density") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", hjust = 0.5))
})

# ── Walkthrough ──────────────────────────────────────────────────────────────
output$wilcox_walkthrough <- renderUI({
  s   <- wilcox_samples(); req(s)
  res <- wilcox_run();     req(res)

  paired <- input$wilcox_test_options == "paired"
  alpha  <- input$wilcox_alpha %||% 0.05
  alt_label <- switch(input$wilcox_alternative %||% "two.sided",
    "two.sided" = "\\(H_1: F_1 \\neq F_2\\)",
    "greater"   = "\\(H_1: F_1 > F_2\\)",
    "less"      = "\\(H_1: F_1 < F_2\\)")

  test_name <- if (paired) "Wilcoxon signed-rank test" else "Wilcoxon rank-sum (Mann-Whitney) test"
  n1 <- length(s$x); n2 <- length(s$y)
  W  <- as.numeric(res$statistic)
  p  <- res$p.value
  decision <- if (p < alpha) "Reject \\(H_0\\)" else "Fail to reject \\(H_0\\)"

  withMathJax(
    tags$div(class = "stat-walkthrough",
      h4(test_name),
      p(tags$b("Step 1 — Hypotheses.")),
      p("\\(H_0: F_1 = F_2\\) (the two distributions are identical), versus ", alt_label, "."),
      p(tags$b("Step 2 — Compute ranks.")),
      p(if (paired) {
        "Pair the two samples, compute differences, then rank the absolute differences. Sum the ranks of positive differences (\\(W^+\\)) and negative differences (\\(W^-\\)). \\(W\\) is the smaller of the two."
      } else {
        "Combine all observations from both samples, rank them from 1 to \\(N = n_1 + n_2\\) (averaging ranks for ties), then sum the ranks for sample 1 to get \\(W\\)."
      }),
      p(tags$b("Step 3 — Test statistic.")),
      p(sprintf("With \\(n_1 = %d\\), \\(n_2 = %d\\): \\(W = %g\\).", n1, n2, W)),
      p(tags$b("Step 4 — p-value & decision.")),
      p(sprintf("\\(p = %.4g\\); at \\(\\alpha = %g\\): %s.", p, alpha, decision))
    )
  )
})

# ── Effect size (rank-biserial r) ────────────────────────────────────────────
output$wilcox_effect_size <- renderPrint({
  s <- wilcox_samples()
  if (is.null(s)) { cat("Select valid variables to compute effect size.\n"); return() }
  paired <- input$wilcox_test_options == "paired"
  tryCatch(
    print(rank_biserial(s$x, s$y, paired = paired)),
    error = function(e) cat("Could not compute effect size:", conditionMessage(e), "\n")
  )
})
