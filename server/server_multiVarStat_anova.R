#__________________________________________________________________________________________________________
# ANOVA SERVER
# ANOVA000
#__________________________________________________________________________________________________________

# Initial outcome picker populates from column select
observeEvent(input$main_column_select, {
  updatePickerInput(session, "anova_Select_D", choices = input$main_column_select)
})

# When outcome changes, refresh predictor multi-picker (exclude outcome)
observeEvent(input$anova_Select_D, {
  updatePickerInput(session, "anova_Select_multVars",
                    choices = input$main_column_select[
                      !(input$main_column_select %in% input$anova_Select_D)
                    ])
})

# When predictors change, interaction pickers and categorical picker follow
observeEvent(input$anova_Select_multVars, {
  updatePickerInput(session, "anova_joinVar1",                choices = input$anova_Select_multVars)
  updatePickerInput(session, "anova_joinVar2",                choices = input$anova_Select_multVars)
  updatePickerInput(session, "anova_Select_CategoricalVar",   choices = input$anova_Select_multVars)
  updateMultiInput (session, "anova_multiInput_finalVars",
                    choices = my_anova_choices(), selected = NULL)
})

# When categorical selection changes, rebuild interaction pickers
# (as.factor() wraps replace bare names)
observeEvent(input$anova_Select_CategoricalVar, {
  original_choices <- input$anova_Select_multVars
  factor_choices   <- if (length(input$anova_Select_CategoricalVar) > 0) {
    paste0("as.factor(", input$anova_Select_CategoricalVar, ")")
  } else character(0)
  new_choices <- c(
    original_choices[!original_choices %in% input$anova_Select_CategoricalVar],
    factor_choices
  )
  updatePickerInput(session, "anova_joinVar1", choices = new_choices)
  updatePickerInput(session, "anova_joinVar2", choices = new_choices)
  updateMultiInput (session, "anova_multiInput_finalVars",
                    choices = my_anova_choices(), selected = NULL)
})

# ── Interaction terms (stored in rv, not a global vector) ────────────────────
observeEvent(input$anova_join_together_button, {
  x1 <- input$anova_joinVar1
  x2 <- input$anova_joinVar2
  req(nchar(x1 %||% "") > 0, nchar(x2 %||% "") > 0)
  new_term <- paste0(x1, "*", x2)
  if (!(new_term %in% rv$anova_interaction_terms))
    rv$anova_interaction_terms <- c(rv$anova_interaction_terms, new_term)
})

# Display current interaction terms with remove buttons
output$anova_interaction_terms_display <- renderUI({
  if (length(rv$anova_interaction_terms) == 0)
    return(tags$em(style = "color:#888; font-size:12px;", "No interaction terms added yet."))
  div(
    lapply(rv$anova_interaction_terms, function(term) {
      tags$span(class = "anova-interaction-chip",
        style = "display:inline-block; background:#e8eef3; border:1px solid #b8d9ef; border-radius:12px; padding:2px 8px; margin:2px; font-size:12px;",
        term,
        tags$a(href = "#", style = "margin-left:6px; color:#c0392b; text-decoration:none;",
               onclick = sprintf(
                 "Shiny.setInputValue('anova_interaction_remove', '%s', {priority: 'event'}); return false;",
                 term),
               icon("times"))
      )
    })
  )
})

observeEvent(input$anova_interaction_remove, {
  rv$anova_interaction_terms <- setdiff(rv$anova_interaction_terms, input$anova_interaction_remove)
  updateMultiInput(session, "anova_multiInput_finalVars",
                   choices = my_anova_choices(), selected = NULL)
}, ignoreInit = TRUE)

# Rebuild the "final variables" multiInput when interaction terms list changes
observe({
  invalidateLater(0)  # no-op; we'll trigger via observer below
})
observeEvent(rv$anova_interaction_terms, {
  updateMultiInput(session, "anova_multiInput_finalVars",
                   choices = my_anova_choices(), selected = NULL)
}, ignoreInit = TRUE)

# Final candidate variables for the model multiInput:
# original predictors (minus categorical) + as.factor(cat) + interaction terms
my_anova_choices <- reactive({
  req(input$anova_Select_multVars)
  original_choices <- input$anova_Select_multVars
  factor_choices   <- if (length(input$anova_Select_CategoricalVar) > 0) {
    paste0("as.factor(", input$anova_Select_CategoricalVar, ")")
  } else character(0)
  new_choices <- c(
    original_choices[!original_choices %in% input$anova_Select_CategoricalVar],
    factor_choices,
    rv$anova_interaction_terms
  )
  new_choices
})

# Switch to ANOVA Table tab when Run is pressed
observeEvent(input$anova_run_button, {
  updateTabsetPanel(session, "anova_tabbox", selected = "ANOVA Table")
})

# Fit the model
anova_Output <- eventReactive(input$anova_run_button, {
  y <- input$anova_Select_D
  X <- input$anova_multiInput_finalVars
  req(length(X) >= 1)
  phrase <- paste(X, collapse = " + ")
  fml    <- paste(y, "~", phrase)
  aov(as.formula(fml), data = df_to_use())
})

get_factors <- reactive({
  y <- input$anova_Select_D
  X <- input$anova_multiInput_finalVars
  req(length(X) >= 1)
  factorstr <- paste(X, collapse = "+")
  sub("\\s", "", unlist(strsplit(factorstr, "[*+:]")))
})

# ── Outputs ──────────────────────────────────────────────────────────────────

output$anova_dataview <- renderPrint({
  req(input$main_column_select)
  print(df_to_use())
})

output$anova_table <- renderPrint({
  aov.model <- anova_Output()
  print(aov.model)
  print(summary(aov.model))
  cat("Coefficients\n")
  print(aov.model$coefficients)
})

output$anova_boxPlot <- renderPlot({
  y <- input$anova_Select_D
  X <- input$anova_multiInput_finalVars
  req(length(X) >= 1)
  phrase <- paste(X, collapse = " + ")
  f <- paste(y, "~", phrase)
  boxplot(as.formula(f), data = df_to_use(),
          ylab = y, xlab = paste(X, collapse = " "))
})

output$anova_residualPlot <- renderPlot({
  aov.model <- anova_Output()
  pv <- ad.test(aov.model$residuals)$p.value
  layout(matrix(c(1, 2, 3, 4), 2, 2, byrow = TRUE))
  hist(aov.model$residuals, col = "cyan",
       main = paste("Anderson-Darling p =", round(pv, 4)))
  plot(aov.model$fitted, aov.model$residuals); abline(h = 0, col = "red")
  plot(aov.model, which = 2)
  plot(aov.model$residuals)
})

output$anova_turkey <- renderPrint({
  aov.model <- anova_Output()
  out <- HSD.test(aov.model, get_factors(), " ")
  print(out)
})

output$anova_TurkeyPlot <- renderPlot({
  aov.model <- anova_Output()
  out <- HSD.test(aov.model, get_factors())
  par(cex = 1, mar = c(3, 8, 1, 1))
  bar.group(out$groups, horiz = TRUE, col = "cyan",
            xlim = c(0, max(out$means[, 1] * 1.2)), las = 1)
})

output$anova_effect_size <- renderPrint({
  aov.model <- anova_Output()
  print(eta_squared(aov.model))
})

output$anova_shapiro <- renderPrint({
  aov.model <- anova_Output()
  print(shapiro.test(aov.model$residuals))
})

output$anova_levene <- renderPrint({
  y_var  <- input$anova_Select_D
  x_vars <- input$anova_multiInput_finalVars
  req(length(x_vars) >= 1)
  f <- as.formula(paste(y_var, "~", paste(x_vars, collapse = "+")))
  print(levene_test(df_to_use(), f))
})
