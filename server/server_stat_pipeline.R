#__________________________________________________________________________________________________________
# ANALYSIS PIPELINE SERVER
# Sequential workflow: capture analyses → reorder → Run All → stacked results.
# Parallel structure to server_gallery.R but ordered and result-rendering instead of thumbnail.
#__________________________________________________________________________________________________________

# ── Helpers ──────────────────────────────────────────────────────────────────

# safe_df_to_use defined in server_gallery.R (catches shiny.silent.error from req())

stat_type_icon  <- function(t) switch(t,
  descriptive = "table", ttest = "calculator", chisq = "table-cells",
  wilcox = "music", kruskal = "layer-group", anova = "layer-group",
  anova2 = "th", corr = "chart-line", variance = "scale-balanced", "flask")

stat_type_label <- function(t) switch(t,
  descriptive = "Descriptive", ttest = "t-test", chisq = "χ²",
  wilcox = "Wilcoxon", kruskal = "Kruskal-Wallis", anova = "ANOVA",
  anova2 = "2-way ANOVA", corr = "Correlation", variance = "Variance", t)

stat_tab_map <- c(
  descriptive = "inner_descriptive", ttest = "inner_ttest", chisq = "inner_chisq",
  wilcox = "inner_wilcox", kruskal = "inner_kruskal", anova = "inner_anova",
  anova2 = "inner_anova2", corr = "inner_corr", variance = "inner_variance"
)

capture_ids <- function(ids) setNames(lapply(ids, function(id) input[[id]]), ids)

# ── Capture functions (one per test) ────────────────────────────────────────

capture_descriptive_settings <- function() {
  capture_ids(c("TABLEONE_VARS", "TABLEONE_ACTIVATE_SUBCLASSES",
                "TABLEONE_CHOOSE_CATEGORICAL", "TABLEONE_CHOOSE_STRATA",
                "TABLEONE_CHOOSE_NONNORMAL", "tableone_view_mode",
                "TABLEONE_SUMMARY_OPTIONS", "TABLEONE_ACTIVATE_STRATA"))
}

capture_ttest_settings <- function() {
  capture_ids(c("sample", "ttest_data_input_options",
                "var1", "ttest_one_nullHypothesis", "ttest_alternative_hypothesis", "ttest_alpha_value",
                "two_samp_ttest_var1", "two_samp_ttest_var2",
                "two_samp_ttest_numerical_group", "two_samp_ttest_categorical_group",
                "two_samp_ttest_varequal", "two_samp_ttest_nullHypothesis",
                "two_samp_ttest_alternative_hypothesis", "two_samp_ttest_alpha_value",
                "paired_ttest_var1", "paired_ttest_var2",
                "paired_ttest_group_numerical", "paired_ttest_group_categorical",
                "paired_ttest_nullHypothesis", "paired_ttest_alternative_hypothesis",
                "paired_ttest_alpha_value"))
}

capture_chisq_settings <- function() {
  capture_ids(c("chisquared_input1", "chisquared_input2",
                "cs_yates_correction_box", "cs_use_fisher"))
}

capture_wilcox_settings <- function() {
  capture_ids(c("wilcox_test_options", "wilcox_data_import_options",
                "wilcox_input1", "wilcox_input2",
                "wilcox_group_numerical", "wilcox_group_categorical",
                "wilcox_alternative", "wilcox_alpha"))
}

capture_kruskal_settings <- function() {
  capture_ids(c("kruskal_outcome", "kruskal_group",
                "kruskal_posthoc", "kruskal_adjust"))
}

capture_anova_settings <- function() {
  s <- capture_ids(c("anova_Select_D", "anova_Select_multVars",
                     "anova_Select_CategoricalVar", "anova_multiInput_finalVars"))
  s$anova_interaction_terms <- isolate(rv$anova_interaction_terms)
  s
}

capture_anova2_settings <- function() {
  capture_ids(c("anova2_outcome", "anova2_factor_a", "anova2_factor_b",
                "anova2_include_interaction", "anova2_ss_type"))
}

capture_corr_settings <- function() {
  capture_ids(c("corr_mode", "corr_var1", "corr_var2", "corr_vars",
                "corr_method", "corr_alt", "corr_alpha"))
}

capture_variance_settings <- function() {
  capture_ids(c("variance_outcome", "variance_group",
                "variance_test", "variance_center"))
}

# ── Run-from-settings functions ──────────────────────────────────────────────
# Each returns a list with optional slots:
#   $title       — short description of the analysis (string)
#   $text_lines  — character vector printed verbatim
#   $plot        — ggplot object (or NULL)
#   $tables      — named list of data.frames (or NULL)
#   $note        — error/info string
# A NULL return is treated as "this test type does not render in pipeline".

capture_text <- function(...) {
  args <- list(...)
  out <- character(0)
  for (a in args) {
    if (is.null(a)) next
    if (inherits(a, "character")) out <- c(out, a)
    else out <- c(out, utils::capture.output(print(a)))
  }
  out
}

run_descriptive_from_settings <- function(s, df) {
  if (is.null(df)) return(list(title = "Descriptive", text_lines = "No data loaded."))
  vars     <- intersect(names(df), s$TABLEONE_VARS %||% character(0))
  if (length(vars) == 0) vars <- names(df)
  cat_vars <- intersect(names(df), s$TABLEONE_CHOOSE_CATEGORICAL %||% character(0))
  strata_val <- s$TABLEONE_CHOOSE_STRATA %||% ""
  strata <- if (nchar(strata_val) > 0 && strata_val != "(none)" && strata_val %in% names(df))
              strata_val else NULL
  nn <- intersect(names(df), s$TABLEONE_CHOOSE_NONNORMAL %||% character(0))
  out <- tryCatch({
    t1 <- tableone::CreateTableOne(vars       = vars,
                                   data       = df,
                                   factorVars = cat_vars,
                                   strata     = strata)
    capture.output(print(t1, nonnormal = nn, printToggle = TRUE))
  }, error = function(e) paste("TableOne failed:", conditionMessage(e)))
  title <- if (!is.null(strata)) sprintf("Descriptive Statistics (stratified by %s)", strata)
           else "Descriptive Statistics"
  list(title = title, text_lines = out)
}

run_ttest_from_settings <- function(s, df) {
  if (is.null(df)) return(list(title = "t-test", text_lines = "No data loaded."))
  mode <- s$sample %||% "oneSamp"
  alpha_var <- switch(mode,
    "oneSamp"   = s$ttest_alpha_value,
    "twoSamp"   = s$two_samp_ttest_alpha_value,
    "pairedSamp" = s$paired_ttest_alpha_value)
  alt <- switch(mode,
    "oneSamp"   = s$ttest_alternative_hypothesis,
    "twoSamp"   = s$two_samp_ttest_alternative_hypothesis,
    "pairedSamp" = s$paired_ttest_alternative_hypothesis) %||% "two.sided"
  alpha <- alpha_var %||% 0.05
  tryCatch({
    if (mode == "oneSamp") {
      v <- s$var1
      if (!v %in% names(df)) return(list(title = "t-test (one-sample)",
                                          text_lines = "Column not found in data."))
      res <- t.test(df[[v]], mu = s$ttest_one_nullHypothesis %||% 0,
                    alternative = alt, conf.level = 1 - alpha)
      title <- sprintf("t-test (one-sample): %s vs μ₀ = %g", v, s$ttest_one_nullHypothesis %||% 0)
    } else if (mode == "twoSamp") {
      mu0 <- s$two_samp_ttest_nullHypothesis %||% 0
      ve  <- isTRUE(s$two_samp_ttest_varequal == "y")
      if (identical(s$ttest_data_input_options, "num_col")) {
        v1 <- s$two_samp_ttest_var1; v2 <- s$two_samp_ttest_var2
        if (!all(c(v1, v2) %in% names(df))) return(list(title = "t-test (two-sample)",
                                                         text_lines = "Column not found in data."))
        res <- t.test(df[[v1]], df[[v2]], mu = mu0, alternative = alt,
                      var.equal = ve, conf.level = 1 - alpha)
        title <- sprintf("t-test (two-sample): %s vs %s", v1, v2)
      } else {
        nv <- s$two_samp_ttest_numerical_group; gv <- s$two_samp_ttest_categorical_group
        if (!all(c(nv, gv) %in% names(df))) return(list(title = "t-test (two-sample)",
                                                         text_lines = "Column not found in data."))
        res <- t.test(df[[nv]] ~ df[[gv]], mu = mu0, alternative = alt,
                      var.equal = ve, conf.level = 1 - alpha)
        title <- sprintf("t-test (two-sample): %s by %s", nv, gv)
      }
    } else {
      mu0 <- s$paired_ttest_nullHypothesis %||% 0
      if (identical(s$ttest_data_input_options, "num_col")) {
        v1 <- s$paired_ttest_var1; v2 <- s$paired_ttest_var2
        if (!all(c(v1, v2) %in% names(df))) return(list(title = "t-test (paired)",
                                                         text_lines = "Column not found in data."))
        res <- t.test(df[[v1]], df[[v2]], paired = TRUE, mu = mu0,
                      alternative = alt, conf.level = 1 - alpha)
        title <- sprintf("t-test (paired): %s vs %s", v1, v2)
      } else {
        nv <- s$paired_ttest_group_numerical; gv <- s$paired_ttest_group_categorical
        if (!all(c(nv, gv) %in% names(df))) return(list(title = "t-test (paired)",
                                                         text_lines = "Column not found in data."))
        res <- t.test(df[[nv]] ~ df[[gv]], paired = TRUE, mu = mu0,
                      alternative = alt, conf.level = 1 - alpha)
        title <- sprintf("t-test (paired): %s by %s", nv, gv)
      }
    }
    list(title = title,
         text_lines = capture_text(res,
           sprintf("Decision at α = %g: %s", alpha,
                   if (res$p.value < alpha) "REJECT H0" else "FAIL TO REJECT H0")))
  }, error = function(e) list(title = "t-test", text_lines = paste("Failed:", conditionMessage(e))))
}

run_chisq_from_settings <- function(s, df) {
  if (is.null(df)) return(list(title = "Chi-squared", text_lines = "No data loaded."))
  v1 <- s$chisquared_input1; v2 <- s$chisquared_input2
  if (!all(c(v1, v2) %in% names(df)))
    return(list(title = "Chi-squared", text_lines = "Column not found in data."))
  tryCatch({
    tab <- table(df[[v1]], df[[v2]])
    res <- if (isTRUE(s$cs_use_fisher)) fisher.test(tab)
           else chisq.test(tab, correct = isTRUE(s$cs_yates_correction_box))
    list(title = sprintf("χ² test: %s × %s", v1, v2),
         text_lines = c(capture_text("Contingency table:", addmargins(tab), "", res)))
  }, error = function(e) list(title = "Chi-squared", text_lines = paste("Failed:", conditionMessage(e))))
}

run_wilcox_from_settings <- function(s, df) {
  if (is.null(df)) return(list(title = "Wilcoxon", text_lines = "No data loaded."))
  paired <- identical(s$wilcox_test_options, "paired")
  alt    <- s$wilcox_alternative %||% "two.sided"
  alpha  <- s$wilcox_alpha %||% 0.05
  tryCatch({
    if (identical(s$wilcox_data_import_options, "num_col")) {
      v1 <- s$wilcox_input1; v2 <- s$wilcox_input2
      if (!all(c(v1, v2) %in% names(df))) return(list(title = "Wilcoxon",
                                                       text_lines = "Column not found in data."))
      res   <- wilcox.test(df[[v1]], df[[v2]], paired = paired, alternative = alt)
      title <- sprintf("Wilcoxon: %s vs %s", v1, v2)
    } else {
      nv <- s$wilcox_group_numerical; gv <- s$wilcox_group_categorical
      if (!all(c(nv, gv) %in% names(df))) return(list(title = "Wilcoxon",
                                                       text_lines = "Column not found in data."))
      res   <- wilcox.test(df[[nv]] ~ df[[gv]], paired = paired, alternative = alt)
      title <- sprintf("Wilcoxon: %s by %s", nv, gv)
    }
    list(title = title,
         text_lines = capture_text(res,
           sprintf("Decision at α = %g: %s", alpha,
                   if (res$p.value < alpha) "REJECT H0" else "FAIL TO REJECT H0")))
  }, error = function(e) list(title = "Wilcoxon", text_lines = paste("Failed:", conditionMessage(e))))
}

run_kruskal_from_settings <- function(s, df) {
  if (is.null(df)) return(list(title = "Kruskal-Wallis", text_lines = "No data loaded."))
  yv <- s$kruskal_outcome; gv <- s$kruskal_group
  if (!all(c(yv, gv) %in% names(df)))
    return(list(title = "Kruskal-Wallis", text_lines = "Column not found in data."))
  tryCatch({
    d   <- data.frame(y = df[[yv]], g = factor(df[[gv]]))
    res <- kruskal.test(y ~ g, data = d)
    eff <- tryCatch(rstatix::kruskal_effsize(d, y ~ g), error = function(e) NULL)
    posthoc <- NULL
    if (!identical(s$kruskal_posthoc, "none")) {
      adjust <- s$kruskal_adjust %||% "bonferroni"
      posthoc <- tryCatch(rstatix::dunn_test(d, y ~ g, p.adjust.method = adjust),
                          error = function(e) NULL)
    }
    list(title = sprintf("Kruskal-Wallis: %s by %s", yv, gv),
         text_lines = c(capture_text(res),
           if (!is.null(eff)) c("", "Effect size (ε²):", capture_text(eff)) else NULL,
           if (!is.null(posthoc)) c("", "Pairwise comparisons (Dunn):",
                                     capture_text(as.data.frame(posthoc))) else NULL))
  }, error = function(e) list(title = "Kruskal-Wallis", text_lines = paste("Failed:", conditionMessage(e))))
}

run_anova_from_settings <- function(s, df) {
  if (is.null(df)) return(list(title = "ANOVA", text_lines = "No data loaded."))
  y <- s$anova_Select_D
  X <- s$anova_multiInput_finalVars
  if (is.null(y) || length(X) == 0)
    return(list(title = "ANOVA", text_lines = "No outcome or predictors selected."))
  tryCatch({
    fml <- as.formula(paste(y, "~", paste(X, collapse = " + ")))
    fit <- aov(fml, data = df)
    list(title = sprintf("ANOVA: %s ~ %s", y, paste(X, collapse = " + ")),
         text_lines = c(capture_text(summary(fit)),
                        "", "Coefficients:", capture_text(fit$coefficients),
                        "", "Effect size (η²):", capture_text(eta_squared(fit))))
  }, error = function(e) list(title = "ANOVA", text_lines = paste("Failed:", conditionMessage(e))))
}

run_anova2_from_settings <- function(s, df) {
  if (is.null(df)) return(list(title = "2-way ANOVA", text_lines = "No data loaded."))
  yv <- s$anova2_outcome; a <- s$anova2_factor_a; b <- s$anova2_factor_b
  if (!all(c(yv, a, b) %in% names(df)))
    return(list(title = "2-way ANOVA", text_lines = "Column not found in data."))
  tryCatch({
    d <- data.frame(y = df[[yv]], a = factor(df[[a]]), b = factor(df[[b]]))
    d <- d[complete.cases(d), , drop = FALSE]
    fml <- if (isTRUE(s$anova2_include_interaction)) y ~ a * b else y ~ a + b
    fit <- lm(fml, data = d)
    ss_type <- s$anova2_ss_type %||% "II"
    anova_tab <- if (ss_type == "I") anova(fit) else car::Anova(fit, type = ss_type)
    list(title = sprintf("2-way ANOVA: %s ~ %s %s %s",
                          yv, a, if (isTRUE(s$anova2_include_interaction)) "*" else "+", b),
         text_lines = c(capture_text(anova_tab),
                        "", "Effect sizes (partial η²):",
                        capture_text(eta_squared(fit, partial = TRUE))))
  }, error = function(e) list(title = "2-way ANOVA", text_lines = paste("Failed:", conditionMessage(e))))
}

run_corr_from_settings <- function(s, df) {
  if (is.null(df)) return(list(title = "Correlation", text_lines = "No data loaded."))
  method <- s$corr_method %||% "pearson"
  if (identical(s$corr_mode, "matrix")) {
    vars <- intersect(s$corr_vars %||% character(0), names(df))
    num_vars <- vars[sapply(df[vars], is.numeric)]
    if (length(num_vars) < 2)
      return(list(title = "Correlation matrix", text_lines = "Need ≥2 numeric variables."))
    rmat <- cor(df[, num_vars, drop = FALSE], use = "pairwise.complete.obs", method = method)
    list(title = sprintf("Correlation matrix (%s)", method),
         text_lines = capture_text("Correlation matrix:", round(rmat, 3)))
  } else {
    v1 <- s$corr_var1; v2 <- s$corr_var2
    if (!all(c(v1, v2) %in% names(df)))
      return(list(title = "Correlation", text_lines = "Column not found in data."))
    alt   <- s$corr_alt   %||% "two.sided"
    alpha <- s$corr_alpha %||% 0.05
    tryCatch({
      res <- cor.test(df[[v1]], df[[v2]], method = method,
                      alternative = alt, conf.level = 1 - alpha)
      list(title = sprintf("Correlation (%s): %s vs %s", method, v1, v2),
           text_lines = c(capture_text(res),
             sprintf("Decision at α = %g: %s", alpha,
                     if (res$p.value < alpha) "REJECT H0" else "FAIL TO REJECT H0")))
    }, error = function(e) list(title = "Correlation",
                                 text_lines = paste("Failed:", conditionMessage(e))))
  }
}

run_variance_from_settings <- function(s, df) {
  if (is.null(df)) return(list(title = "Variance test", text_lines = "No data loaded."))
  yv <- s$variance_outcome; gv <- s$variance_group
  if (!all(c(yv, gv) %in% names(df)))
    return(list(title = "Variance test", text_lines = "Column not found in data."))
  tryCatch({
    d   <- data.frame(y = df[[yv]], g = factor(df[[gv]]))
    test <- s$variance_test %||% "ftest"
    if (test == "ftest") {
      lvl <- levels(d$g)
      if (length(lvl) != 2)
        return(list(title = "F-test", text_lines = "F-test requires exactly 2 groups."))
      res <- var.test(d$y[d$g == lvl[1]], d$y[d$g == lvl[2]])
      title_str <- sprintf("F-test for equal variances: %s by %s", yv, gv)
    } else if (test == "levene") {
      center <- if (identical(s$variance_center, "mean")) mean else median
      res <- car::leveneTest(y ~ g, data = d, center = center)
      title_str <- sprintf("Levene's test: %s by %s", yv, gv)
    } else {
      res <- bartlett.test(y ~ g, data = d)
      title_str <- sprintf("Bartlett's test: %s by %s", yv, gv)
    }
    list(title = title_str, text_lines = capture_text(res))
  }, error = function(e) list(title = "Variance test", text_lines = paste("Failed:", conditionMessage(e))))
}

run_dispatch <- function(type, settings, df) {
  fn <- switch(type,
    descriptive = run_descriptive_from_settings,
    ttest       = run_ttest_from_settings,
    chisq       = run_chisq_from_settings,
    wilcox      = run_wilcox_from_settings,
    kruskal     = run_kruskal_from_settings,
    anova       = run_anova_from_settings,
    anova2      = run_anova2_from_settings,
    corr        = run_corr_from_settings,
    variance    = run_variance_from_settings,
    NULL)
  if (is.null(fn)) return(list(title = "Unknown", text_lines = paste("Unknown type:", type)))
  tryCatch(fn(settings, df),
           error = function(e) list(title = type, text_lines = paste("Run failed:", conditionMessage(e))))
}

# ── Restore (Edit) functions ─────────────────────────────────────────────────

restore_stat_settings <- function(type, s) {
  if (type == "descriptive") {
    if (!is.null(s$TABLEONE_VARS))
      updatePickerInput(session, "TABLEONE_VARS", selected = s$TABLEONE_VARS)
    if (!is.null(s$TABLEONE_ACTIVATE_SUBCLASSES))
      updateRadioGroupButtons(session, "TABLEONE_ACTIVATE_SUBCLASSES", selected = s$TABLEONE_ACTIVATE_SUBCLASSES)
    if (!is.null(s$TABLEONE_CHOOSE_CATEGORICAL))
      updatePickerInput(session, "TABLEONE_CHOOSE_CATEGORICAL", selected = s$TABLEONE_CHOOSE_CATEGORICAL)
    # Strata: prefer new picker value; if absent fall back to old switch+picker pair
    if (!is.null(s$TABLEONE_CHOOSE_STRATA) && nchar(s$TABLEONE_CHOOSE_STRATA) > 0) {
      updatePickerInput(session, "TABLEONE_CHOOSE_STRATA", selected = s$TABLEONE_CHOOSE_STRATA)
    } else if (isTRUE(s$TABLEONE_ACTIVATE_STRATA) && !is.null(s$TABLEONE_CHOOSE_STRATA)) {
      updatePickerInput(session, "TABLEONE_CHOOSE_STRATA", selected = s$TABLEONE_CHOOSE_STRATA)
    } else {
      updatePickerInput(session, "TABLEONE_CHOOSE_STRATA", selected = "(none)")
    }
    if (!is.null(s$TABLEONE_CHOOSE_NONNORMAL))
      updatePickerInput(session, "TABLEONE_CHOOSE_NONNORMAL", selected = s$TABLEONE_CHOOSE_NONNORMAL)
    if (!is.null(s$tableone_view_mode))
      updateRadioGroupButtons(session, "tableone_view_mode", selected = s$tableone_view_mode)
  } else if (type == "ttest") {
    if (!is.null(s$sample))                    updateRadioButtons(session, "sample", selected = s$sample)
    if (!is.null(s$ttest_data_input_options))  updateRadioButtons(session, "ttest_data_input_options", selected = s$ttest_data_input_options)
    if (!is.null(s$var1))                      updateSelectInput(session, "var1", selected = s$var1)
    if (!is.null(s$two_samp_ttest_var1))       updateSelectInput(session, "two_samp_ttest_var1", selected = s$two_samp_ttest_var1)
    if (!is.null(s$two_samp_ttest_var2))       updateSelectInput(session, "two_samp_ttest_var2", selected = s$two_samp_ttest_var2)
    if (!is.null(s$two_samp_ttest_numerical_group)) updateSelectInput(session, "two_samp_ttest_numerical_group", selected = s$two_samp_ttest_numerical_group)
    if (!is.null(s$two_samp_ttest_categorical_group)) updateSelectInput(session, "two_samp_ttest_categorical_group", selected = s$two_samp_ttest_categorical_group)
    if (!is.null(s$paired_ttest_var1))         updateSelectInput(session, "paired_ttest_var1", selected = s$paired_ttest_var1)
    if (!is.null(s$paired_ttest_var2))         updateSelectInput(session, "paired_ttest_var2", selected = s$paired_ttest_var2)
  } else if (type == "chisq") {
    if (!is.null(s$chisquared_input1)) updateSelectInput(session, "chisquared_input1", selected = s$chisquared_input1)
    if (!is.null(s$chisquared_input2)) updateSelectInput(session, "chisquared_input2", selected = s$chisquared_input2)
    updatePrettyCheckbox(session, "cs_yates_correction_box", value = isTRUE(s$cs_yates_correction_box))
    updatePrettyCheckbox(session, "cs_use_fisher",            value = isTRUE(s$cs_use_fisher))
  } else if (type == "wilcox") {
    if (!is.null(s$wilcox_test_options))         updateRadioGroupButtons(session, "wilcox_test_options", selected = s$wilcox_test_options)
    if (!is.null(s$wilcox_data_import_options))  updateRadioGroupButtons(session, "wilcox_data_import_options", selected = s$wilcox_data_import_options)
    if (!is.null(s$wilcox_input1))               updateSelectInput(session, "wilcox_input1", selected = s$wilcox_input1)
    if (!is.null(s$wilcox_input2))               updateSelectInput(session, "wilcox_input2", selected = s$wilcox_input2)
    if (!is.null(s$wilcox_group_numerical))      updateSelectInput(session, "wilcox_group_numerical", selected = s$wilcox_group_numerical)
    if (!is.null(s$wilcox_group_categorical))    updateSelectInput(session, "wilcox_group_categorical", selected = s$wilcox_group_categorical)
    if (!is.null(s$wilcox_alternative))          updateRadioGroupButtons(session, "wilcox_alternative", selected = s$wilcox_alternative)
    if (!is.null(s$wilcox_alpha))                updateSliderInput(session, "wilcox_alpha", value = s$wilcox_alpha)
  } else if (type == "kruskal") {
    if (!is.null(s$kruskal_outcome)) updateSelectInput(session, "kruskal_outcome", selected = s$kruskal_outcome)
    if (!is.null(s$kruskal_group))   updateSelectInput(session, "kruskal_group",   selected = s$kruskal_group)
    if (!is.null(s$kruskal_posthoc)) updateRadioGroupButtons(session, "kruskal_posthoc", selected = s$kruskal_posthoc)
    if (!is.null(s$kruskal_adjust))  updateRadioGroupButtons(session, "kruskal_adjust",  selected = s$kruskal_adjust)
  } else if (type == "anova") {
    if (!is.null(s$anova_Select_D))             updatePickerInput(session, "anova_Select_D", selected = s$anova_Select_D)
    if (!is.null(s$anova_Select_multVars))      updatePickerInput(session, "anova_Select_multVars", selected = s$anova_Select_multVars)
    if (!is.null(s$anova_Select_CategoricalVar)) updatePickerInput(session, "anova_Select_CategoricalVar", selected = s$anova_Select_CategoricalVar)
    if (!is.null(s$anova_interaction_terms))    rv$anova_interaction_terms <- s$anova_interaction_terms
    if (!is.null(s$anova_multiInput_finalVars)) updateMultiInput(session, "anova_multiInput_finalVars", selected = s$anova_multiInput_finalVars)
  } else if (type == "anova2") {
    if (!is.null(s$anova2_outcome))  updateSelectInput(session, "anova2_outcome",  selected = s$anova2_outcome)
    if (!is.null(s$anova2_factor_a)) updateSelectInput(session, "anova2_factor_a", selected = s$anova2_factor_a)
    if (!is.null(s$anova2_factor_b)) updateSelectInput(session, "anova2_factor_b", selected = s$anova2_factor_b)
    updatePrettyCheckbox(session, "anova2_include_interaction", value = isTRUE(s$anova2_include_interaction))
    if (!is.null(s$anova2_ss_type))  updateRadioGroupButtons(session, "anova2_ss_type", selected = s$anova2_ss_type)
  } else if (type == "corr") {
    if (!is.null(s$corr_mode))   updateRadioGroupButtons(session, "corr_mode", selected = s$corr_mode)
    if (!is.null(s$corr_var1))   updateSelectInput(session, "corr_var1", selected = s$corr_var1)
    if (!is.null(s$corr_var2))   updateSelectInput(session, "corr_var2", selected = s$corr_var2)
    if (!is.null(s$corr_vars))   updatePickerInput(session, "corr_vars", selected = s$corr_vars)
    if (!is.null(s$corr_method)) updateRadioGroupButtons(session, "corr_method", selected = s$corr_method)
    if (!is.null(s$corr_alt))    updateRadioGroupButtons(session, "corr_alt",    selected = s$corr_alt)
    if (!is.null(s$corr_alpha))  updateSliderInput(session, "corr_alpha", value = s$corr_alpha)
  } else if (type == "variance") {
    if (!is.null(s$variance_outcome)) updateSelectInput(session, "variance_outcome", selected = s$variance_outcome)
    if (!is.null(s$variance_group))   updateSelectInput(session, "variance_group",   selected = s$variance_group)
    if (!is.null(s$variance_test))    updateRadioGroupButtons(session, "variance_test", selected = s$variance_test)
    if (!is.null(s$variance_center))  updateRadioGroupButtons(session, "variance_center", selected = s$variance_center)
  }
}

# ── Append-to-pipeline helper + per-test save observers ─────────────────────

append_to_pipeline <- function(type, capture_fn) {
  tryCatch({
    settings <- capture_fn()
    label <- stat_type_label(type)
    short <- switch(type,
      ttest    = isolate(input$var1 %||% input$two_samp_ttest_numerical_group %||% input$two_samp_ttest_var1 %||% ""),
      chisq    = isolate(paste(input$chisquared_input1 %||% "", "vs",
                                input$chisquared_input2 %||% "")),
      wilcox   = isolate(input$wilcox_group_numerical %||% input$wilcox_input1 %||% ""),
      kruskal  = isolate(paste(input$kruskal_outcome %||% "", "by", input$kruskal_group %||% "")),
      anova    = isolate(input$anova_Select_D %||% ""),
      anova2   = isolate(paste(input$anova2_outcome %||% "", "by",
                                input$anova2_factor_a %||% "", "×", input$anova2_factor_b %||% "")),
      corr     = isolate(paste(input$corr_var1 %||% "", "vs", input$corr_var2 %||% "")),
      variance = isolate(paste(input$variance_outcome %||% "", "by", input$variance_group %||% "")),
      ""
    )
    short <- trimws(short)
    if (nchar(short) == 0 || identical(short, "by")) short <- "untitled"
    name  <- paste0(label, " — ", short)
    entry <- list(
      id         = paste0("stat_", as.integer(Sys.time()), "_", type),
      name       = name,
      type       = type,
      created_at = Sys.time(),
      settings   = settings
    )
    rv$analyses <- c(rv$analyses, list(entry))
    showNotification(paste0('"', name, '" added to pipeline.'),
                     type = "message", duration = 3)
  }, error = function(e) {
    showNotification(paste("Could not add:", conditionMessage(e)),
                     type = "error", duration = 5)
  })
}

observeEvent(input$descriptive_save_to_pipeline,
  append_to_pipeline("descriptive", capture_descriptive_settings), ignoreInit = TRUE)
observeEvent(input$ttest_save_to_pipeline,
  append_to_pipeline("ttest",       capture_ttest_settings),       ignoreInit = TRUE)
observeEvent(input$chisq_save_to_pipeline,
  append_to_pipeline("chisq",       capture_chisq_settings),       ignoreInit = TRUE)
observeEvent(input$wilcox_save_to_pipeline,
  append_to_pipeline("wilcox",      capture_wilcox_settings),      ignoreInit = TRUE)
observeEvent(input$kruskal_save_to_pipeline,
  append_to_pipeline("kruskal",     capture_kruskal_settings),     ignoreInit = TRUE)
observeEvent(input$anova_save_to_pipeline,
  append_to_pipeline("anova",       capture_anova_settings),       ignoreInit = TRUE)
observeEvent(input$anova2_save_to_pipeline,
  append_to_pipeline("anova2",      capture_anova2_settings),      ignoreInit = TRUE)
observeEvent(input$corr_save_to_pipeline,
  append_to_pipeline("corr",        capture_corr_settings),        ignoreInit = TRUE)
observeEvent(input$variance_save_to_pipeline,
  append_to_pipeline("variance",    capture_variance_settings),    ignoreInit = TRUE)

# ── Pipeline UI ──────────────────────────────────────────────────────────────

output$pipeline_tab_ui <- renderUI({
  if (length(rv$analyses) == 0)
    return(div(class = "gallery-empty",
      tags$i(class = "fa fa-list-check",
             style = "font-size:48px; color:#cbd5e0; margin-bottom:12px;"),
      h4("No analyses queued"),
      p(style = "color:#888; font-size:13px;",
        "Use ", tags$strong("Add to Pipeline"),
        " on any test tab to build a sequential analysis workflow.")
    ))

  tagList(
    div(class = "dp-toolbar",
      div(class = "dp-toolbar-left",
        tags$strong(style = "color:#fff;", icon("list-check"),
                    paste0(" Pipeline (", length(rv$analyses), " step",
                           if (length(rv$analyses) != 1) "s" else "", ")"))
      ),
      div(class = "dp-toolbar-right",
        actionButton("pipeline_run_all", "Run All",
                     icon = icon("play"), class = "dp-tb-btn"),
        actionButton("pipeline_clear", "Clear All",
                     icon = icon("trash"), class = "dp-tb-btn")
      )
    ),

    div(class = "pipeline-list",
      lapply(seq_along(rv$analyses), function(i) {
        e <- rv$analyses[[i]]
        n <- length(rv$analyses)
        up_js     <- sprintf("Shiny.setInputValue('pipeline_move_up','%s',{priority:'event'});",   e$id)
        down_js   <- sprintf("Shiny.setInputValue('pipeline_move_down','%s',{priority:'event'});", e$id)
        open_js   <- sprintf("Shiny.setInputValue('pipeline_open_card','%s',{priority:'event'});", e$id)
        rename_js <- sprintf("event.stopPropagation(); Shiny.setInputValue('pipeline_rename_request','%s',{priority:'event'}); return false;", e$id)
        delete_js <- sprintf("event.stopPropagation(); Shiny.setInputValue('pipeline_delete_card','%s',{priority:'event'}); return false;", e$id)
        div(class = "pipeline-row",
          div(class = "pipeline-row-order",
            tags$a(href = "#", class = "pipeline-arrow-btn",
                   title = "Move up", onclick = up_js,
                   if (i == 1) tagList(style = "visibility:hidden;", icon("arrow-up")) else icon("arrow-up")),
            tags$a(href = "#", class = "pipeline-arrow-btn",
                   title = "Move down", onclick = down_js,
                   if (i == n) tagList(style = "visibility:hidden;", icon("arrow-down")) else icon("arrow-down"))
          ),
          tags$span(class = "pipeline-row-index", paste0(i, ".")),
          tags$a(href = "#", class = "pipeline-row-main", onclick = open_js,
            title = "Click to open in editor",
            tags$span(class = "pipeline-row-type",
                      icon(stat_type_icon(e$type)), " ", stat_type_label(e$type)),
            tags$span(class = "pipeline-row-name", e$name)
          ),
          div(class = "pipeline-row-actions",
            tags$a(href = "#", class = "gallery-card-action-btn",
                   title = "Rename", onclick = rename_js, icon("pen")),
            tags$a(href = "#", class = "gallery-card-action-btn gallery-card-delete",
                   title = "Delete", onclick = delete_js, icon("trash"))
          )
        )
      })
    ),

    hr(),
    h4(style = "color:#2c3e50;", "Results"),
    uiOutput("pipeline_results_stack")
  )
})

# ── Unified row observers ────────────────────────────────────────────────────

pipeline_rename_target <- reactiveVal(NULL)

observeEvent(input$pipeline_open_card, {
  id <- input$pipeline_open_card
  e  <- Find(function(x) x$id == id, rv$analyses)
  req(!is.null(e))
  restore_stat_settings(e$type, e$settings)
  updateTabsetPanel(session, "stat_inner_tabs", selected = stat_tab_map[[e$type]])
}, ignoreInit = TRUE)

observeEvent(input$pipeline_delete_card, {
  id <- input$pipeline_delete_card
  e  <- Find(function(x) x$id == id, rv$analyses)
  rv$analyses <- Filter(function(x) x$id != id, rv$analyses)
  if (!is.null(e))
    showNotification(paste0('"', e$name, '" removed from pipeline.'),
                     type = "message", duration = 3)
}, ignoreInit = TRUE)

observeEvent(input$pipeline_move_up, {
  id <- input$pipeline_move_up
  idx <- which(vapply(rv$analyses, function(x) identical(x$id, id), logical(1)))
  if (length(idx) == 1 && idx > 1) {
    a <- rv$analyses
    a[c(idx - 1, idx)] <- a[c(idx, idx - 1)]
    rv$analyses <- a
  }
}, ignoreInit = TRUE)

observeEvent(input$pipeline_move_down, {
  id <- input$pipeline_move_down
  idx <- which(vapply(rv$analyses, function(x) identical(x$id, id), logical(1)))
  if (length(idx) == 1 && idx < length(rv$analyses)) {
    a <- rv$analyses
    a[c(idx, idx + 1)] <- a[c(idx + 1, idx)]
    rv$analyses <- a
  }
}, ignoreInit = TRUE)

observeEvent(input$pipeline_rename_request, {
  id <- input$pipeline_rename_request
  e  <- Find(function(x) x$id == id, rv$analyses)
  req(!is.null(e))
  pipeline_rename_target(id)
  showModal(modalDialog(
    title = "Rename analysis",
    textInput("pipeline_rename_text", "New name", value = e$name, width = "100%"),
    footer = tagList(
      modalButton("Cancel"),
      actionButton("pipeline_rename_confirm", "Rename", class = "btn btn-primary")
    ),
    size = "s", easyClose = TRUE
  ))
}, ignoreInit = TRUE)

observeEvent(input$pipeline_rename_confirm, {
  removeModal()
  id       <- isolate(pipeline_rename_target())
  new_name <- trimws(input$pipeline_rename_text %||% "")
  if (is.null(id) || nchar(new_name) == 0) return()
  rv$analyses <- lapply(rv$analyses, function(x) {
    if (x$id == id) { x$name <- new_name; x } else x
  })
  pipeline_rename_target(NULL)
}, ignoreInit = TRUE)

observeEvent(input$pipeline_clear, {
  if (length(rv$analyses) == 0) return()
  rv$analyses <- list()
  rv$pipeline_run_counter <- 0L
  showNotification("Pipeline cleared.", type = "message", duration = 3)
}, ignoreInit = TRUE)

observeEvent(input$pipeline_run_all, {
  rv$pipeline_run_counter <- isolate(rv$pipeline_run_counter) + 1L
}, ignoreInit = TRUE)

# ── Results stack ────────────────────────────────────────────────────────────

output$pipeline_results_stack <- renderUI({
  if (length(rv$analyses) == 0) return(NULL)
  if (isolate(rv$pipeline_run_counter) == 0L)
    return(div(style = "color:#888; padding:12px;",
               "Click ", tags$b("Run All"), " to execute the pipeline against the current data."))

  df <- safe_df_to_use()
  if (is.null(df))
    return(div(style = "color:#888; padding:12px;", "No data loaded."))

  tagList(
    lapply(seq_along(rv$analyses), function(i) {
      e   <- rv$analyses[[i]]
      res <- run_dispatch(e$type, e$settings, df)
      div(class = "stat-result-card",
        div(class = "stat-result-title",
          tags$span(class = "stat-result-num", paste0("Step ", i)),
          tags$span(class = "stat-result-name",
                    icon(stat_type_icon(e$type)), " ", e$name)
        ),
        if (!is.null(res$title))
          div(class = "stat-result-subtitle", res$title),
        if (length(res$text_lines) > 0)
          tags$pre(class = "stat-result-output",
                   paste(res$text_lines, collapse = "\n")),
        if (!is.null(res$note))
          div(class = "stat-result-note", res$note)
      )
    })
  )
})

# Rebuild results stack whenever data changes, analyses change, or Run All fires
observeEvent(rv$pipeline_run_counter, {
  # touches the output via reactive dependency in renderUI
}, ignoreInit = TRUE)
