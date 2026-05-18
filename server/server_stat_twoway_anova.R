#__________________________________________________________________________________________________________
# TWO-WAY ANOVA SERVER
#__________________________________________________________________________________________________________

observeEvent(input$main_column_select, {
  df  <- isolate(df_to_use())
  num <- if (!is.null(df)) names(df)[sapply(df, is.numeric)]  else character(0)
  fac <- if (!is.null(df)) names(df)[!sapply(df, is.numeric)] else character(0)
  updateSelectInput(session, "anova2_outcome",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "anova2_factor_a",
                    choices  = c("", input$main_column_select),
                    selected = if (length(fac) >= 1) fac[1] else "")
  updateSelectInput(session, "anova2_factor_b",
                    choices  = c("", input$main_column_select),
                    selected = if (length(fac) >= 2) fac[2] else "")
})

anova2_model <- reactive({
  df <- df_to_use()
  req(df,
      nchar(input$anova2_outcome  %||% "") > 0,
      nchar(input$anova2_factor_a %||% "") > 0,
      nchar(input$anova2_factor_b %||% "") > 0)
  yv <- input$anova2_outcome
  a  <- input$anova2_factor_a
  b  <- input$anova2_factor_b
  if (!all(c(yv, a, b) %in% names(df))) return(NULL)
  d <- data.frame(y = df[[yv]],
                  a = factor(df[[a]]),
                  b = factor(df[[b]]))
  d <- d[complete.cases(d), , drop = FALSE]
  fml <- if (isTRUE(input$anova2_include_interaction)) y ~ a * b else y ~ a + b
  list(
    fit = tryCatch(lm(fml, data = d), error = function(e) NULL),
    d   = d, a_name = a, b_name = b, y_name = yv
  )
})

output$anova2_table <- renderPrint({
  m <- anova2_model()
  if (is.null(m) || is.null(m$fit)) {
    cat("Select outcome and two factor variables.\n"); return()
  }
  ss_type <- input$anova2_ss_type %||% "II"
  tryCatch({
    if (ss_type == "I") {
      print(anova(m$fit))
    } else {
      print(car::Anova(m$fit, type = ss_type))
    }
  }, error = function(e) cat("ANOVA failed:", conditionMessage(e), "\n"))
})

output$anova2_effect_size <- renderPrint({
  m <- anova2_model()
  if (is.null(m) || is.null(m$fit)) {
    cat("Select outcome and two factor variables.\n"); return()
  }
  tryCatch(print(eta_squared(m$fit, partial = TRUE)),
           error = function(e) cat("Could not compute η²:", conditionMessage(e), "\n"))
})

output$anova2_interaction_plot <- renderPlot({
  m <- anova2_model(); req(m, m$fit)
  d <- m$d
  ggplot(d, aes(x = a, y = y, color = b, group = b)) +
    stat_summary(fun = mean, geom = "line", linewidth = 0.9) +
    stat_summary(fun = mean, geom = "point", size = 3) +
    stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.15, alpha = 0.7) +
    labs(x = m$a_name, y = m$y_name, color = m$b_name) +
    theme_minimal()
})

output$anova2_tukey <- renderPrint({
  m <- anova2_model()
  if (is.null(m) || is.null(m$fit)) {
    cat("Select outcome and two factor variables.\n"); return()
  }
  tryCatch({
    av  <- aov(if (isTRUE(input$anova2_include_interaction)) y ~ a * b else y ~ a + b,
               data = m$d)
    out <- TukeyHSD(av)
    print(out)
  }, error = function(e) cat("Tukey HSD failed:", conditionMessage(e), "\n"))
})
