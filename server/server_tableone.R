#__________________________________________________________________________________________________________
# DESCRIPTIVE STATISTICS (TableOne) SERVER
# TABLEONE000
#__________________________________________________________________________________________________________

# ── Choices and auto-selection when data columns change ─────────────────────
observeEvent(input$main_column_select, {
  df   <- isolate(df_to_use())
  cols <- input$main_column_select

  # Auto-detect: non-numeric columns default to "categorical"
  cat_default <- if (!is.null(df)) intersect(cols, names(df)[!sapply(df, is.numeric)])
                 else character(0)
  num_cols    <- if (!is.null(df)) intersect(cols, names(df)[sapply(df, is.numeric)])
                 else character(0)

  updatePickerInput(session, "TABLEONE_VARS",
                    choices = cols, selected = cols)
  updatePickerInput(session, "TABLEONE_CHOOSE_CATEGORICAL",
                    choices = cols, selected = cat_default)
  updatePickerInput(session, "TABLEONE_CHOOSE_STRATA",
                    choices  = c("(none)", cols),
                    selected = "(none)")
  updatePickerInput(session, "TABLEONE_CHOOSE_NONNORMAL",
                    choices = num_cols, selected = NULL)
})

# Refresh nonnormal options when categorical changes (continuous = numeric − marked categorical)
observeEvent(input$TABLEONE_CHOOSE_CATEGORICAL, {
  df <- isolate(df_to_use())
  if (is.null(df)) return()
  num_cols <- intersect(input$main_column_select, names(df)[sapply(df, is.numeric)])
  non_cat  <- setdiff(num_cols, input$TABLEONE_CHOOSE_CATEGORICAL)
  current  <- isolate(input$TABLEONE_CHOOSE_NONNORMAL)
  updatePickerInput(session, "TABLEONE_CHOOSE_NONNORMAL",
                    choices  = non_cat,
                    selected = intersect(current, non_cat))
}, ignoreInit = TRUE)

# Mirror strata picker → hidden TABLEONE_ACTIVATE_STRATA (compat with capture/restore)
observeEvent(input$TABLEONE_CHOOSE_STRATA, {
  use_strata <- !is.null(input$TABLEONE_CHOOSE_STRATA) &&
                input$TABLEONE_CHOOSE_STRATA != "(none)"
  updateMaterialSwitch(session, "TABLEONE_ACTIVATE_STRATA", value = use_strata)
}, ignoreInit = TRUE)

# ── Core: build the TableOne object once, reuse for both views ──────────────
# Wait until the variable picker has been initialised before running CreateTableOne;
# otherwise the moment the data loads we run TableOne against every column twice
# (once with the stale picker state, again once the picker populates).
tableone_obj <- reactive({
  df <- df_to_use()
  req(df, nrow(df) > 0)

  vars <- input$TABLEONE_VARS
  req(!is.null(vars), length(vars) > 0)
  vars <- intersect(vars, names(df))
  req(length(vars) > 0)

  cat_vars   <- intersect(input$TABLEONE_CHOOSE_CATEGORICAL %||% character(0), vars)
  strata_var <- if (!is.null(input$TABLEONE_CHOOSE_STRATA) &&
                    input$TABLEONE_CHOOSE_STRATA != "(none)" &&
                    input$TABLEONE_CHOOSE_STRATA %in% names(df)) {
    input$TABLEONE_CHOOSE_STRATA
  } else NULL

  tryCatch({
    if (!is.null(strata_var)) {
      tableone::CreateTableOne(vars       = vars,
                               data       = df,
                               factorVars = cat_vars,
                               strata     = strata_var)
    } else {
      tableone::CreateTableOne(vars       = vars,
                               data       = df,
                               factorVars = cat_vars)
    }
  }, error = function(e) {
    message("CreateTableOne failed: ", conditionMessage(e))
    NULL
  })
})

# Convert a TableOne (or sub-table) into a character matrix using
# tableone's own print method with printToggle = FALSE.
# showAllLevels is FALSE by default — it expands the row count and slows wide tables.
tableone_matrix <- function(t1, view_mode, nonnormal) {
  if (is.null(t1)) return(NULL)
  tryCatch({
    if (identical(view_mode, "Categorical Variables")) {
      print(t1$CatTable, printToggle = FALSE, showAllLevels = TRUE)
    } else if (identical(view_mode, "Continuous Variables")) {
      print(t1$ContTable, printToggle = FALSE, nonnormal = nonnormal)
    } else {
      print(t1, printToggle = FALSE, nonnormal = nonnormal)
    }
  }, error = function(e) {
    message("TableOne print failed: ", conditionMessage(e))
    NULL
  })
}

# ── Formatted DT output (default view) ──────────────────────────────────────
empty_dt <- function(note) {
  DT::datatable(
    data.frame(Note = note, stringsAsFactors = FALSE),
    rownames = FALSE,
    options  = list(dom = "t", ordering = FALSE)
  )
}

output$tableone_dt <- DT::renderDataTable({
  t1 <- tableone_obj()
  if (is.null(t1)) return(empty_dt("Pick variables above to see a summary."))

  view_mode <- input$TABLEONE_ACTIVATE_SUBCLASSES %||% "All"
  nn        <- input$TABLEONE_CHOOSE_NONNORMAL    %||% character(0)
  mat       <- tableone_matrix(t1, view_mode, nn)
  if (is.null(mat) || nrow(mat) == 0)
    return(empty_dt(sprintf("No %s variables to display.",
                            switch(view_mode,
                              "Continuous Variables"  = "continuous",
                              "Categorical Variables" = "categorical",
                              ""))))

  # Build the DT input as a data.frame keyed on the original matrix column names.
  # Going through cbind preserves the strata column names (which may contain "=").
  mat_df <- as.data.frame(mat, stringsAsFactors = FALSE, check.names = FALSE)
  df_out <- cbind(Variable = rownames(mat), mat_df, stringsAsFactors = FALSE)
  df_out[] <- lapply(df_out, function(x) if (is.character(x)) trimws(x) else x)

  DT::datatable(
    df_out,
    rownames = FALSE,
    filter   = "none",
    class    = "cell-border stripe compact hover dp-summary-table",
    options  = list(
      dom        = "t",
      paging     = FALSE,
      ordering   = FALSE,
      scrollX    = TRUE,
      columnDefs = list(
        list(className = "dt-left",   targets = 0),
        list(className = "dt-center", targets = "_all")
      )
    )
  )
})

# ── Raw text output (toggle) ────────────────────────────────────────────────
output$tableone_summary_output <- renderPrint({
  t1 <- tableone_obj()
  if (is.null(t1)) { cat("Configure variables above to see the summary.\n"); return() }
  view_mode <- input$TABLEONE_ACTIVATE_SUBCLASSES %||% "All"
  nn        <- input$TABLEONE_CHOOSE_NONNORMAL    %||% character(0)
  summary_mode <- identical(input$TABLEONE_SUMMARY_OPTIONS, "summary")

  if (identical(view_mode, "Categorical Variables")) {
    if (summary_mode) print(summary(t1$CatTable)) else print(t1$CatTable)
  } else if (identical(view_mode, "Continuous Variables")) {
    if (summary_mode) print(summary(t1$ContTable))
    else              print(t1$ContTable, nonnormal = nn)
  } else {
    if (summary_mode) print(summary(t1))
    else              print(t1, nonnormal = nn)
  }
})
