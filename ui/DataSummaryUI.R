SUBTAB_DATASUMMARY <- tabItem(tabName = "TAB_DATASUMMARY",

  # ── Section 1: Overview value boxes ──────────────────────────────────────
  fluidRow(
    valueBoxOutput("ds_nrow",    width = 2),
    valueBoxOutput("ds_ncol",    width = 2),
    valueBoxOutput("ds_n_num",   width = 2),
    valueBoxOutput("ds_n_cat",   width = 2),
    valueBoxOutput("ds_n_miss",  width = 2),
    valueBoxOutput("ds_pct_complete", width = 2)
  ),

  # ── Section 2: Descriptive statistics table ───────────────────────────────
  box(
    title = "Descriptive Statistics", status = "primary",
    solidHeader = TRUE, collapsible = TRUE, width = NULL,
    gt::gt_output("ds_gtsummary_table")
  ),

  # ── Section 3: Numeric distributions ─────────────────────────────────────
  box(
    title = "Numeric Variable Distributions", status = "primary",
    solidHeader = TRUE, collapsible = TRUE, width = NULL,
    fluidRow(
      column(width = 3,
             sliderInput("ds_bins", "Histogram Bins",
                         min = 5, max = 80, value = 20, step = 5))
    ),
    shinycssloaders::withSpinner(plotOutput("ds_hist_plot", height = "500px"))
  ),

  # ── Section 4: Categorical distributions ─────────────────────────────────
  box(
    title = "Categorical Variable Distributions", status = "primary",
    solidHeader = TRUE, collapsible = TRUE, width = NULL,
    shinycssloaders::withSpinner(plotOutput("ds_cat_plot", height = "500px"))
  ),

  # ── Section 5: Correlation heatmap ───────────────────────────────────────
  box(
    title = "Correlation Heatmap (Numeric Variables)", status = "primary",
    solidHeader = TRUE, collapsible = TRUE, width = NULL,
    shinycssloaders::withSpinner(plotOutput("ds_corr_plot", height = "500px"))
  ),

  # ── Section 6: Missing data chart ────────────────────────────────────────
  box(
    title = "Missing Data by Column", status = "warning",
    solidHeader = TRUE, collapsible = TRUE, width = NULL,
    shinycssloaders::withSpinner(plotOutput("ds_missing_plot", height = "400px"))
  )
)
