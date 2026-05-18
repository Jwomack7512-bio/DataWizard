#This tab corresponds to the "Correlation" pill in the Statistical Testing hub
#-------------------------------------------------------------------------
#  Justin Womack
#  Last Update: May 17, 2026
#  ZSPH/MCW, Milwaukee, WI, USA
#-------------------------------------------------------------------------

CORR_CONTENT <- tagList(

  # ── Toolbar ──────────────────────────────────────────────────────────────
  div(class = "dp-toolbar",
    div(class = "dp-toolbar-left",
      tags$strong(style = "color:#fff;", icon("chart-line"), " Correlation"),
      tags$span(style = "color:rgba(255,255,255,0.65); margin-left:10px; font-size:11px;",
                "Pearson · Spearman · Kendall  ·  pairwise or matrix")
    ),
    div(class = "dp-toolbar-right",
      actionButton("corr_save_to_pipeline", "Add to Pipeline",
                   icon = icon("plus"), class = "dp-tb-btn"),
      dropdownButton(
        status = "default", icon = icon("info"), width = "600px",
        size = "xs", right = TRUE,
        tooltip = tooltipOptions(title = "About this test", placement = "left"),
        h4("Correlation"),
        p(tags$b("Pairwise:"), " single correlation between two variables with CI, p-value, scatter plot."),
        p(tags$b("Matrix:"), " r and p value matrices across multiple variables with heatmap visualization."),
        p(tags$b("Methods:"), " Pearson (linear, normality assumed), Spearman (rank-based), Kendall (rank-based, smaller samples).")
      )
    )
  ),

  fluidRow(
    column(width = 4,
      box(
        title = "Inputs", status = "primary", solidHeader = FALSE,
        collapsible = TRUE, width = NULL,
        radioGroupButtons("corr_mode", "Mode",
                          choices = c("Pairwise" = "pairwise",
                                      "Matrix"   = "matrix"),
                          status  = "primary"),
        conditionalPanel(condition = "input.corr_mode == 'pairwise'",
          selectInput("corr_var1", "Variable 1", choices = ""),
          selectInput("corr_var2", "Variable 2", choices = "")
        ),
        conditionalPanel(condition = "input.corr_mode == 'matrix'",
          pickerInput("corr_vars", "Variables (≥2)",
                      choices  = character(),
                      multiple = TRUE,
                      options  = list(`actions-box` = TRUE))
        ),
        hr(),
        radioGroupButtons("corr_method", "Method",
                          choices = c("Pearson"  = "pearson",
                                      "Spearman" = "spearman",
                                      "Kendall"  = "kendall"),
                          status  = "primary"),
        conditionalPanel(condition = "input.corr_mode == 'pairwise'",
          radioGroupButtons("corr_alt", "Alternative",
                            choices = c("\\( \\neq \\)" = "two.sided",
                                        "\\( > \\)"    = "greater",
                                        "\\( < \\)"    = "less"),
                            individual = TRUE,
                            checkIcon = list(
                              yes = tags$i(class = "fa fa-circle",   style = "color: steelblue"),
                              no  = tags$i(class = "fa fa-circle-o", style = "color: steelblue"))),
          sliderInput("corr_alpha",
                      label = "Significance level \\(\\alpha = \\)",
                      min = 0.001, max = 0.20, value = 0.05, step = 0.005)
        )
      )
    ),
    column(width = 8,
      conditionalPanel(condition = "input.corr_mode == 'pairwise'",
        box(
          title = "Results", status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          verbatimTextOutput("corr_results")
        ),
        box(
          title = "Scatter Plot", status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          plotOutput("corr_scatter")
        )
      ),
      conditionalPanel(condition = "input.corr_mode == 'matrix'",
        box(
          title = "Correlation Matrix (r)", status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          verbatimTextOutput("corr_matrix_r")
        ),
        box(
          title = "p-value Matrix", status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          verbatimTextOutput("corr_matrix_p")
        ),
        box(
          title = "Heatmap", status = "primary",
          solidHeader = FALSE, collapsible = TRUE, width = NULL,
          plotOutput("corr_heatmap")
        )
      )
    )
  )
)

SUBTAB_CORR <- tabItem(tabName = "TAB_CORR", CORR_CONTENT)
