#This tab corresponds to the "Descriptive Statistics" pill in the Statistical Testing hub
#-------------------------------------------------------------------------
#  Justin Womack
#  August 14, 2020
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

DESCRIPTIVE_CONTENT <- tagList(

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      tags$strong(style = "color:#fff;", icon("table"), " Descriptive Statistics"),
      tags$span(style = "color:rgba(255,255,255,0.65); margin-left:10px; font-size:11px;",
                "Summary table with optional group comparison (TableOne)")
    ),
    div(class = "dp-toolbar-right",
      actionButton("descriptive_save_to_pipeline", "Add to Pipeline",
                   icon = icon("plus"), class = "dp-tb-btn")
    )
  ),

  # Hidden backward-compat inputs (kept so older pipeline-saved sessions still load)
  shinyjs::hidden(
    div(id = "tableone_hidden_compat",
      selectInput("TABLEONE_SUMMARY_OPTIONS", NULL,
                  choices = c("mean/sd", "summary"), selected = "mean/sd"),
      materialSwitch("TABLEONE_ACTIVATE_STRATA", NULL, value = FALSE)
    )
  ),

  # ── Intro banner ─────────────────────────────────────────────────────────
  div(class = "stat-intro-banner",
    icon("circle-info"),
    span("Generate a summary of your dataset — counts, means, and proportions, optionally split by a grouping variable. This is what's commonly called a ", tags$em("\"Table 1\""), " in publications.")
  ),

  # ── Configure panel ──────────────────────────────────────────────────────
  div(class = "dp-panel",
    div(class = "dp-panel-title", icon("sliders"), " Configure summary"),

    fluidRow(
      column(width = 6,
        pickerInput("TABLEONE_VARS",
                    "Variables to include",
                    choices  = character(),
                    multiple = TRUE,
                    options  = list(`actions-box` = TRUE,
                                    `selected-text-format` = "count > 3",
                                    `live-search` = TRUE)),
        tags$small(class = "input-help",
          "Columns to summarise. Numeric columns are shown as ",
          tags$em("mean (SD)"), "; text/factor columns as ", tags$em("n (%)"), ".")
      ),
      column(width = 6,
        pickerInput("TABLEONE_CHOOSE_STRATA",
                    "Group by (optional)",
                    choices  = c("(none)"),
                    selected = "(none)",
                    options  = list(`live-search` = TRUE)),
        tags$small(class = "input-help",
          "Pick a categorical column to split the table into side-by-side groups (e.g. compare ", tags$em("male"), " vs ", tags$em("female"), "). Leave as ", tags$em("(none)"), " for a single column.")
      )
    ),

    tags$details(
      tags$summary(class = "dp-advanced-toggle",
                   icon("gear"), " Advanced — fix variable types"),
      div(class = "dp-advanced-body",
        fluidRow(
          column(width = 6,
            pickerInput("TABLEONE_CHOOSE_CATEGORICAL",
                        "Treat as categorical",
                        choices  = character(),
                        multiple = TRUE,
                        options  = list(`actions-box` = TRUE, `live-search` = TRUE)),
            tags$small(class = "input-help",
              tags$b("Use this when:"), " a numeric column actually represents categories — e.g. ",
              tags$code("0/1"), " for ", tags$em("No/Yes"), " or integer codes for diagnoses. Listed columns will be summarised as counts and percentages instead of mean (SD).")
          ),
          column(width = 6,
            pickerInput("TABLEONE_CHOOSE_NONNORMAL",
                        "Show as median [IQR]",
                        choices  = character(),
                        multiple = TRUE,
                        options  = list(`actions-box` = TRUE, `live-search` = TRUE)),
            tags$small(class = "input-help",
              tags$b("Use this when:"), " a continuous variable is ", tags$em("skewed"),
              " (long-tailed, e.g. income, hospital length-of-stay). Listed columns are reported as ",
              tags$em("median [Q1, Q3]"), " instead of ", tags$em("mean (SD)"), ".")
          )
        )
      )
    )
  ),

  # ── Output controls ──────────────────────────────────────────────────────
  div(class = "dp-toolbar dp-toolbar-light",
    div(class = "dp-toolbar-left",
      radioGroupButtons("TABLEONE_ACTIVATE_SUBCLASSES",
                        label   = NULL,
                        choices = c("All variables" = "All",
                                    "Continuous"    = "Continuous Variables",
                                    "Categorical"   = "Categorical Variables"),
                        selected = "All",
                        status   = "primary",
                        size     = "sm")
    ),
    div(class = "dp-toolbar-right",
      tags$span(class = "toolbar-light-label", "View:"),
      radioGroupButtons("tableone_view_mode",
                        label   = NULL,
                        choices = c("Formatted" = "formatted",
                                    "Raw text"  = "raw"),
                        selected = "formatted",
                        status   = "default",
                        size     = "sm")
    )
  ),

  # ── Output card ──────────────────────────────────────────────────────────
  div(class = "stat-result-card stat-result-card-flush",
    # Default to formatted when the radio hasn't initialised yet
    conditionalPanel(condition = "input.tableone_view_mode != 'raw'",
      shinycssloaders::withSpinner(
        DT::dataTableOutput("tableone_dt"),
        type = 6, color = "#3498db", size = 0.6
      )
    ),
    conditionalPanel(condition = "input.tableone_view_mode == 'raw'",
      tags$pre(class = "stat-result-output",
               verbatimTextOutput("tableone_summary_output", placeholder = TRUE))
    )
  )
)

SUBTAB_TABLEONE <- tabItem(tabName = "TAB_TABLEONE", DESCRIPTIVE_CONTENT)
