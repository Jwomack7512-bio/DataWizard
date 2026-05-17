#______________________________________________________________________________
# SUBTAB: Data Summary
# Provides at-a-glance overview cards, descriptive statistics, distribution
# plots, correlation heatmap, and missing data visualization.
#______________________________________________________________________________

# ── Helpers ──────────────────────────────────────────────────────────────────

ds_num_cols <- reactive({
  req(nrow(df_to_use()) > 0)
  names(df_to_use())[sapply(df_to_use(), is.numeric)]
})

ds_cat_cols <- reactive({
  req(nrow(df_to_use()) > 0)
  names(df_to_use())[sapply(df_to_use(), function(x) is.character(x) | is.factor(x))]
})

# ── Section 1: Value boxes ────────────────────────────────────────────────────

output$ds_nrow <- renderValueBox({
  req(nrow(df_to_use()) > 0)
  valueBox(format(nrow(df_to_use()), big.mark = ","),
           "Rows", icon = icon("list"), color = "blue")
})

output$ds_ncol <- renderValueBox({
  req(nrow(df_to_use()) > 0)
  valueBox(ncol(df_to_use()),
           "Columns", icon = icon("columns"), color = "blue")
})

output$ds_n_num <- renderValueBox({
  req(nrow(df_to_use()) > 0)
  valueBox(length(ds_num_cols()),
           "Numeric Cols", icon = icon("hashtag"), color = "green")
})

output$ds_n_cat <- renderValueBox({
  req(nrow(df_to_use()) > 0)
  valueBox(length(ds_cat_cols()),
           "Categorical Cols", icon = icon("font"), color = "purple")
})

output$ds_n_miss <- renderValueBox({
  req(nrow(df_to_use()) > 0)
  n_miss <- sum(is.na(df_to_use()))
  valueBox(format(n_miss, big.mark = ","),
           "Missing Cells",
           icon = icon("exclamation-triangle"),
           color = ifelse(n_miss == 0, "green", "orange"))
})

output$ds_pct_complete <- renderValueBox({
  req(nrow(df_to_use()) > 0)
  pct <- round((1 - mean(is.na(df_to_use()))) * 100, 1)
  valueBox(paste0(pct, "%"),
           "Complete",
           icon = icon("check-circle"),
           color = ifelse(pct >= 95, "green", ifelse(pct >= 80, "yellow", "orange")))
})

# ── Section 2: gtsummary table ────────────────────────────────────────────────

output$ds_gtsummary_table <- gt::render_gt({
  req(nrow(df_to_use()) > 0)
  df <- df_to_use()
  # limit to 50 columns to avoid timeouts on very wide datasets
  if (ncol(df) > 50) df <- df[, 1:50]
  gtsummary::tbl_summary(df,
                         missing = "ifany",
                         missing_text = "(Missing)") |>
    gtsummary::bold_labels() |>
    gtsummary::as_gt()
})

# ── Section 3: Numeric histograms ─────────────────────────────────────────────

output$ds_hist_plot <- renderPlot({
  req(nrow(df_to_use()) > 0, length(ds_num_cols()) >= 1)
  df <- df_to_use()
  num_cols <- ds_num_cols()
  # limit to 20 numeric columns for readability
  if (length(num_cols) > 20) num_cols <- num_cols[1:20]

  df_long <- tidyr::pivot_longer(df[, num_cols, drop = FALSE],
                                 cols = everything(),
                                 names_to = "variable",
                                 values_to = "value")
  ggplot(df_long, aes(x = value)) +
    geom_histogram(bins = input$ds_bins,
                   fill = "steelblue", color = "white", na.rm = TRUE) +
    facet_wrap(~variable, scales = "free", ncol = 4) +
    labs(x = NULL, y = "Count") +
    theme_minimal() +
    theme(strip.text = element_text(size = 9, face = "bold"))
})

# ── Section 4: Categorical bar charts ─────────────────────────────────────────

output$ds_cat_plot <- renderPlot({
  req(nrow(df_to_use()) > 0, length(ds_cat_cols()) >= 1)
  df <- df_to_use()
  cat_cols <- ds_cat_cols()

  # keep only columns with ≤ 20 unique levels
  cat_cols <- cat_cols[sapply(cat_cols, function(v) {
    n <- length(unique(na.omit(df[[v]])))
    n >= 2 && n <= 20
  })]

  req(length(cat_cols) >= 1)
  if (length(cat_cols) > 16) cat_cols <- cat_cols[1:16]

  # build counts for each column
  counts_list <- lapply(cat_cols, function(v) {
    tbl <- as.data.frame(table(df[[v]], useNA = "ifany"), stringsAsFactors = FALSE)
    colnames(tbl) <- c("level", "n")
    tbl$variable <- v
    tbl$level <- as.character(tbl$level)
    tbl$level[is.na(tbl$level)] <- "(Missing)"
    tbl
  })
  df_counts <- do.call(rbind, counts_list)

  ggplot(df_counts, aes(x = reorder(level, n), y = n, fill = variable)) +
    geom_col(show.legend = FALSE) +
    coord_flip() +
    facet_wrap(~variable, scales = "free", ncol = 3) +
    labs(x = NULL, y = "Count") +
    theme_minimal() +
    theme(strip.text = element_text(size = 9, face = "bold"),
          axis.text.y = element_text(size = 8))
})

# ── Section 5: Correlation heatmap ────────────────────────────────────────────

output$ds_corr_plot <- renderPlot({
  req(nrow(df_to_use()) > 0, length(ds_num_cols()) >= 2)
  df_num <- df_to_use()[, ds_num_cols(), drop = FALSE]
  if (ncol(df_num) > 30) df_num <- df_num[, 1:30]

  corr_mat <- cor(df_num, use = "pairwise.complete.obs")

  # reshape to long
  corr_long <- as.data.frame(as.table(corr_mat), stringsAsFactors = FALSE)
  colnames(corr_long) <- c("Var1", "Var2", "correlation")

  ggplot(corr_long, aes(x = Var1, y = Var2, fill = correlation)) +
    geom_tile(color = "white") +
    geom_text(aes(label = round(correlation, 2)),
              size = 3, color = "black") +
    scale_fill_gradient2(low = "steelblue", mid = "white", high = "firebrick",
                         midpoint = 0, limits = c(-1, 1),
                         name = "r") +
    labs(x = NULL, y = NULL) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
          axis.text.y = element_text(size = 9))
})

# ── Section 6: Missing data bar chart ─────────────────────────────────────────

output$ds_missing_plot <- renderPlot({
  req(nrow(df_to_use()) > 0, sum(is.na(df_to_use())) > 0)

  df <- df_to_use()
  miss_df <- data.frame(
    variable   = names(df),
    pct_missing = round(colMeans(is.na(df)) * 100, 1),
    stringsAsFactors = FALSE
  )
  miss_df <- miss_df[miss_df$pct_missing > 0, ]
  miss_df <- miss_df[order(miss_df$pct_missing, decreasing = TRUE), ]

  ggplot(miss_df, aes(x = reorder(variable, pct_missing), y = pct_missing,
                      fill = pct_missing)) +
    geom_col() +
    geom_text(aes(label = paste0(pct_missing, "%")),
              hjust = -0.1, size = 3.5) +
    coord_flip() +
    scale_fill_gradient(low = "gold", high = "firebrick", name = "% Missing") +
    scale_y_continuous(limits = c(0, 110), expand = c(0, 0)) +
    labs(x = NULL, y = "% Missing") +
    theme_minimal() +
    theme(axis.text.y = element_text(size = 9),
          legend.position = "none")
})
